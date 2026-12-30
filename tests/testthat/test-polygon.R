library(testthat)
library(ggdiagram)

# Drawn points of a shape or layer
built_data <- function(x) {
  ggplot2::ggplot_build(ggplot2::ggplot() + x)$data[[1]]
}

# ── ob_polygon ────────────────────────────────────────────────────────────────

# construction ----
test_that("ob_polygon construction", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  pg <- ob_polygon(pts)
  pg@p <- ob_point(c(0, 2, 1), c(0, 0, 1))
  expect_equal(pg@p[[1]]@x, c(0, 2, 1))
  pg@style <- ob_style(color = "red")
  expect_equal(pg@color, "red")
  expect_s3_class(ob_polygon(pts), "ggdiagram::ob_polygon")
  expect_equal(ob_polygon(pts)@p[[1]]@xy, pts@xy)

  # list of ob_point
  pts2 <- ob_point(c(2, 3, 2.5), c(0, 0, 1))
  expect_equal(ob_polygon(list(pts, pts2))@length, 2L)

  # at least 3 points required
  expect_error(
    ob_polygon(ob_point(c(0, 1), c(0, 1))),
    "needs at least 3"
  )
  pg <- ob_polygon(pts, label = ob_label("a"))
  expect_identical(pg@p, pg[1]@p)
  pg@p <- pts
  # setter makdes points into list
  expect_identical(list(pts), pg@p)
  expect_error(
    pg@vertex_radius <- c(2, 2),
    "The vertex_radius property must be of length 1."
  )
  pg@style <- ob_style(color = "red")
  expect_identical(pg@color, "red")
  expect_identical(pg@point_at(-90), ob_point(0.5, 0))
  expect_identical(
    ob_polygon(pts, label = ob_label("a", fill = "red"))@label@fill,
    "red"
  )
  expect_identical(ob_polygon(pts, label = ob_label(c("a", "b")))@length, 2L)
})

# length ----
test_that("ob_polygon length", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  expect_equal(ob_polygon(pts)@length, 1)

  pts2 <- ob_point(c(2, 3, 2.5), c(0, 0, 1))
  expect_equal(ob_polygon(list(pts, pts2))@length, 2)
})

# center ----
test_that("ob_polygon center", {
  pts <- ob_point(c(0, 2, 1), c(0, 0, 2))
  poly <- ob_polygon(pts)
  expect_equal(poly@center@x, mean(c(0, 2, 1)), tolerance = 1e-10)
  expect_equal(poly@center@y, mean(c(0, 0, 2)), tolerance = 1e-10)

  # two polygons: separate centroids
  pts2 <- ob_point(c(4, 6, 5), c(0, 0, 2))
  poly2 <- ob_polygon(list(pts, pts2))
  expect_equal(poly2@center@x, c(1, 5), tolerance = 1e-10)
  expect_equal(poly2@center@y, c(2 / 3, 2 / 3), tolerance = 1e-10)
})

# bounding_box ----
test_that("ob_polygon bounding_box", {
  pts <- ob_point(c(0, 2, 1), c(0, 0, 3))
  poly <- ob_polygon(pts)
  bb <- poly@bounding_box
  expect_s3_class(bb, "ggdiagram::ob_rectangle")
  expect_equal(bb@west@x, 0, tolerance = 1e-10)
  expect_equal(bb@east@x, 2, tolerance = 1e-10)
  expect_equal(bb@south@y, 0, tolerance = 1e-10)
  expect_equal(bb@north@y, 3, tolerance = 1e-10)
})

# segment ----
test_that("ob_polygon segment", {
  pts <- ob_point(c(0, 2, 1), c(0, 0, 2))
  poly <- ob_polygon(pts)
  s <- poly@segment
  expect_s3_class(s, "ggdiagram::ob_segment")

  # triangle -> 3 segments, closing loop: p1 starts at first vertex, p2 ends back at first vertex
  expect_equal(s@length, 3)
  expect_equal(s@p1@x[[1]], pts@x[[1]], tolerance = 1e-10)
  expect_equal(s@p2@x[[3]], pts@x[[1]], tolerance = 1e-10)
})

# style ----
test_that("ob_polygon style", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))

  poly <- ob_polygon(
    pts,
    color = "blue",
    fill = "red",
    linewidth = 2,
    alpha = 0.5,
    linetype = 2
  )
  expect_equal(poly@color, "blue")
  expect_equal(poly@fill, "red")
  expect_equal(poly@linewidth, 2)
  expect_equal(poly@alpha, 0.5)
  expect_equal(poly@linetype, 2)

  sty <- poly@style
  expect_s3_class(sty, "ggdiagram::ob_style")
  expect_equal(sty@color, "blue")
  expect_equal(sty@fill, "red")

  # style argument
  poly_s <- ob_polygon(pts, style = ob_style(color = "green", fill = "yellow"))
  expect_equal(poly_s@color, "green")
  expect_equal(poly_s@fill, "yellow")

  poly_s@style <- ob_style(color = "blue")
  expect_identical(poly_s@color, "blue")
})

# label ----
test_that("ob_polygon label", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  poly_lbl <- ob_polygon(pts, label = "A")
  expect_s3_class(poly_lbl@label, "ggdiagram::ob_label")
  expect_equal(poly_lbl@label@label, "A")
  # label placed at centroid
  expect_equal(poly_lbl@label@center@x, mean(c(0, 1, 0.5)), tolerance = 1e-6)
  expect_equal(poly_lbl@label@center@y, mean(c(0, 0, 1)), tolerance = 1e-6)

  # multiple polygons, multiple labels
  pts2 <- ob_point(c(2, 3, 2.5), c(0, 0, 1))
  poly_ml <- ob_polygon(list(pts, pts2), label = c("A", "B"))
  expect_equal(poly_ml@label@label, c("A", "B"))
  expect_equal(poly_ml@label@center@x, c(0.5, 2.5), tolerance = 1e-6)
})

# vertex_radius ----
test_that("ob_polygon vertex_radius", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  poly <- ob_polygon(pts, vertex_radius = 0.1)
  expect_equal(poly@vertex_radius, 0.1)

  # vertex_radius renamed to 'radius' in get_tibble
  gt <- get_tibble(poly)
  expect_true("radius" %in% colnames(gt))
  expect_false("vertex_radius" %in% colnames(gt))
})

# id ----
test_that("ob_polygon id", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  poly <- ob_polygon(pts, id = "my_tri")
  expect_equal(poly@id, "my_tri")
})

# tibble ----
test_that("ob_polygon tibble", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  tib <- ob_polygon(pts)@tibble
  expect_true("p" %in% colnames(tib))
  expect_true("group" %in% colnames(tib))
  expect_equal(nrow(tib), 1)

  tib2 <- ob_polygon(pts, color = "blue", fill = "red")@tibble
  expect_true("color" %in% colnames(tib2))
  expect_true("fill" %in% colnames(tib2))
})

# get_tibble ----
test_that("ob_polygon get_tibble", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  gt <- get_tibble(ob_polygon(pts))
  expect_true("x" %in% colnames(gt))
  expect_true("y" %in% colnames(gt))
  expect_true("group" %in% colnames(gt))
  # one polygon with 3 points
  expect_equal(nrow(gt), 3)

  # two polygons
  pts2 <- ob_point(c(2, 3, 2.5, 2), c(0, 0, 1, 1))
  gt2 <- get_tibble(ob_polygon(list(pts, pts2)))
  expect_equal(nrow(gt2), 7)
})

# geom ----
test_that("ob_polygon geom", {
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  built <- built_data(ob_polygon(pts)@geom())
  expect_equal(range(built$x), c(0, 1))
  expect_equal(range(built$y), c(0, 1))
  # a label adds a second layer
  pg <- ob_polygon(pts, label = ob_label("a"))
  expect_length(as.geom(pg), 2)
})

# polygon connect ----

test_that("ob_polygon connect", {
  skip_on_cran()
  pts <- ob_point(c(0, 1, 0.5), c(0, 0, 1))
  pg1 <- ob_polygon(pts)
  pg2 <- ob_polygon(pts + ob_point(3, 0))
  # from edge to edge, on the line between the centers (y = 1/3)
  s <- connect(pg1, pg2)
  expect_equal(s@p1@xy, ob_point(1 - 1 / 6, 1 / 3)@xy)
  expect_equal(s@p2@xy, ob_point(3 + 1 / 6, 1 / 3)@xy)
  # both ends are on the edges (before, inside() called the second
  # "inside", because its edge test needed exact equality)
  expect_equal(inside(s@p1, pg1), 0)
  expect_equal(inside(s@p2, pg2), 0)

  # to and from a point: the polygon end is on its edge, on the line to
  # the point
  s <- connect(ob_point(3, 2), pg1)
  expect_equal(s@p1@xy, ob_point(3, 2)@xy)
  expect_equal(s@p2@xy, ob_point(0.75, 0.5)@xy)
  expect_equal(inside(s@p2, pg1), 0)
  s <- connect(pg1, ob_point(3, 2))
  expect_equal(s@p1@xy, ob_point(0.75, 0.5)@xy)
  # to and from a circle: each end is on its shape's edge
  s <- connect(pg1, ob_circle(ob_point(3, 2)))
  expect_equal(inside(s@p1, pg1), 0)
  expect_equal(distance(s@p2, ob_point(3, 2)), 1)
  s <- connect(ob_circle(ob_point(3, 2)), pg1)
  expect_equal(distance(s@p1, ob_point(3, 2)), 1)
  expect_equal(inside(s@p2, pg1), 0)
})

# ── ob_ngon ───────────────────────────────────────────────────────────────────

# construction ----
test_that("ob_ngon construction", {
  expect_s3_class(ob_ngon(), "ggdiagram::ob_ngon")

  # default values
  ng <- ob_ngon()
  expect_equal(ng@n, 3)
  expect_equal(ng@radius, 1)
  expect_equal(ng@center@x, 0)
  expect_equal(ng@center@y, 0)
  expect_equal(ng@angle@turn, 0)

  # custom construction
  ng2 <- ob_ngon(center = ob_point(1, 2), n = 6, radius = 3)
  expect_equal(ng2@center@x, 1)
  expect_equal(ng2@center@y, 2)
  expect_equal(ng2@n, 6)
  expect_equal(ng2@radius, 3)

  expect_identical(ob_ngon(x = 3)@center@x, 3)
  expect_identical(ob_ngon(y = 3)@center@y, 3)
  ng3 <- ob_ngon(label = ob_label(letters[1:2]))
  expect_length(ng3, 2)
  # the shapes and their labels
  expect_length(as.geom(ng3), 2)
})

# x/y override ----
test_that("ob_ngon x/y override", {
  ng <- ob_ngon(x = 3, y = 4, n = 4, radius = 1)
  expect_equal(ng@center@x, 3)
  expect_equal(ng@center@y, 4)
})

# validation ----
test_that("ob_ngon validation: n >= 3", {
  expect_error(ob_ngon(n = 2), "at least three sides")
  expect_equal(ob_ngon(n = 3)@n, 3)
})

# alternate constructors ----
test_that("ob_ngon alternate constructors", {
  # from side_length
  ng_sl <- ob_ngon(n = 4, side_length = sqrt(2))
  expect_equal(ng_sl@radius, 1, tolerance = 1e-10)

  # from apothem
  ng_ap <- ob_ngon(n = 4, apothem = cos(pi / 4))
  expect_equal(ng_ap@radius, 1, tolerance = 1e-10)

  # both apothem and side_length give same radius for a triangle
  sl_tri <- 2 * sin(pi / 3) # side_length of equilateral triangle with radius 1
  ng_sl3 <- ob_ngon(n = 3, side_length = sl_tri)
  expect_equal(ng_sl3@radius, 1, tolerance = 1e-10)
})

# angle rotation ----
test_that("ob_ngon angle rotation", {
  ng <- ob_ngon(n = 4, radius = 1, angle = 45)
  expect_equal(ng@angle@degree, 45, tolerance = 1e-10)

  # angle stored as turn
  ng_turn <- ob_ngon(n = 4, radius = 1, angle = degree(90))
  expect_equal(ng_turn@angle@turn, 0.25, tolerance = 1e-10)
})

# length ----
test_that("ob_ngon length", {
  expect_equal(ob_ngon()@length, 1)
  ng_v <- ob_ngon(
    center = ob_point(c(0, 1, 2), c(0, 0, 0)),
    n = c(3, 4, 5),
    radius = 1
  )
  expect_equal(ng_v@length, 3)
})

# derived: side_length, apothem, area, perimeter ----
test_that("ob_ngon derived values", {
  # equilateral triangle, radius = 1
  tri <- ob_ngon(n = 3, radius = 1)
  expect_equal(tri@side_length, 2 * sin(pi / 3), tolerance = 1e-10)
  expect_equal(tri@apothem, cos(pi / 3), tolerance = 1e-10)
  expect_equal(
    tri@area,
    3 * tri@side_length * tri@apothem / 2,
    tolerance = 1e-10
  )
  expect_equal(tri@perimeter, 3 * tri@side_length, tolerance = 1e-10)

  # square, radius = 1
  sq <- ob_ngon(n = 4, radius = 1)
  expect_equal(sq@side_length, sqrt(2), tolerance = 1e-10)
  expect_equal(sq@apothem, cos(pi / 4), tolerance = 1e-10)
  expect_equal(sq@area, 2, tolerance = 1e-10)
  expect_equal(sq@perimeter, 4 * sqrt(2), tolerance = 1e-10)
})

# vertices ----
test_that("ob_ngon vertices", {
  # square at angle = 0: vertices at (1,0), (0,1), (-1,0), (0,-1)
  sq <- ob_ngon(n = 4, radius = 1, angle = 0)
  v <- sq@vertices
  expect_s3_class(v, "ggdiagram::ob_point")
  expect_equal(v@length, 4)
  expect_equal(sort(round(v@x, 6)), c(-1, 0, 0, 1))
  expect_equal(sort(round(v@y, 6)), c(-1, 0, 0, 1))

  # all vertices at distance = radius from center
  dists <- sqrt(v@x^2 + v@y^2)
  expect_equal(dists, rep(1, 4), tolerance = 1e-10)
})

# segments ----
test_that("ob_ngon segments", {
  sq <- ob_ngon(n = 4, radius = 1)
  segs <- sq@segment
  expect_s3_class(segs, "ggdiagram::ob_segment")
  expect_equal(segs@length, 4)
})

# circumscribed / inscribed ----
test_that("ob_ngon circumscribed and inscribed circles", {
  sq <- ob_ngon(n = 4, radius = 1)
  expect_s3_class(sq@circumscribed, "ggdiagram::ob_circle")
  expect_equal(sq@circumscribed@radius, 1, tolerance = 1e-10)

  expect_s3_class(sq@inscribed, "ggdiagram::ob_circle")
  expect_equal(sq@inscribed@radius, cos(pi / 4), tolerance = 1e-10)

  # inscribed radius < circumscribed radius
  expect_lt(sq@inscribed@radius, sq@circumscribed@radius)
})

# compass points ----
test_that("ob_ngon compass points", {
  skip_on_cran()
  # square at 45 deg: vertices at (±√2/2, ±√2/2)
  # compass points are point_at(0/90/180/270)
  sq45 <- ob_ngon(n = 4, radius = 1, angle = 45)
  expect_equal(sq45@north@y, sq45@south@y * -1, tolerance = 1e-6)
  expect_equal(sq45@east@x, sq45@west@x * -1, tolerance = 1e-6)
  expect_equal(sq45@north@x, 0, tolerance = 1e-6)
  expect_equal(sq45@east@y, 0, tolerance = 1e-6)
})

# bounding_box ----
test_that("ob_ngon bounding_box", {
  sq45 <- ob_ngon(n = 4, radius = 1, angle = 45)
  bb <- sq45@bounding_box
  expect_s3_class(bb, "ggdiagram::ob_rectangle")
  hw <- sqrt(2) / 2
  expect_equal(bb@west@x, -hw, tolerance = 1e-6)
  expect_equal(bb@east@x, hw, tolerance = 1e-6)
  expect_equal(bb@south@y, -hw, tolerance = 1e-6)
  expect_equal(bb@north@y, hw, tolerance = 1e-6)
})

# point_at ----
test_that("ob_ngon point_at", {
  sq <- ob_ngon(n = 4, radius = 1, angle = 0)
  # at angle 0: right-most midpoint = (1, 0) for n=4 r=1
  p0 <- sq@point_at(degree(0))
  expect_equal(p0@x, 1, tolerance = 1e-6)
  expect_equal(p0@y, 0, tolerance = 1e-6)

  # hexagon at 30 deg (edge midpoint): r_poly = apothem = cos(pi/6)
  # point = (cos(pi/6) * cos(pi/6), cos(pi/6) * sin(pi/6))
  hex <- ob_ngon(n = 6, radius = 1, angle = 0)
  p30 <- hex@point_at(degree(30))
  r30 <- cos(pi / 6)
  expect_equal(p30@x, r30 * cos(pi / 6), tolerance = 1e-6)
  expect_equal(p30@y, r30 * sin(pi / 6), tolerance = 1e-6)

  # an NA angle gives an NA point, as for circles and ellipses (before, it
  # gave the center)
  p3 <- sq@point_at(degree(c(0, NA, 90)))
  expect_equal(p3@length, 3L)
  expect_equal(p3@x, c(1, NA, 0))
  expect_equal(p3@y, c(0, NA, 1))
})

# angle_at ----
test_that("ob_ngon angle_at", {
  sq <- ob_ngon(n = 4, radius = 1, angle = 0)
  expect_equal(sq@angle_at(ob_point(1, 0))@degree, 0, tolerance = 1e-10)
  expect_equal(sq@angle_at(ob_point(0, 1))@degree, 90, tolerance = 1e-10)
  expect_equal(sq@angle_at(ob_point(-1, 0))@degree, 180, tolerance = 1e-10)
})

# normal_at ----
test_that("ob_ngon normal_at", {
  skip_on_cran()
  sq <- ob_ngon(n = 4, radius = 1, angle = 0, color = "black", fill = NA)
  # the square has vertices at 0, 90, 180, and 270 degrees, so the point
  # at 45 degrees is the middle of an edge, and its normal is 1 unit out,
  # perpendicular to that edge
  n_pt <- sq@normal_at(degree(45))
  expect_s3_class(n_pt, "ggdiagram::ob_point")
  expect_equal(sq@point_at(45)@xy, ob_point(0.5, 0.5)@xy)
  expect_equal(n_pt@xy, ob_point(0.5 + sqrt(0.5), 0.5 + sqrt(0.5))@xy)
  expect_equal(distance(n_pt, sq@point_at(45)), 1)
  p <- ob_point(3, 0)
  # at a point: the normal at that point's angle (here a vertex)
  expect_equal(sq@normal_at(p)@xy, ob_point(2, 0)@xy)
  expect_identical(sq@normal_at(degree(45)), sq@normal_at(45))

  # the tangent at 45 degrees is the edge, x + y = 1
  t45 <- sq@tangent_at(45)
  expect_true(S7::S7_inherits(t45, ob_line))
  expect_equal(c(t45@slope, t45@intercept), c(-1, 1))
  # at a vertex, the tangent is perpendicular to the radius
  tp <- sq@tangent_at(p)
  expect_true(S7::S7_inherits(tp, ob_line))
  expect_equal(tp@xintercept, 1)
})

# tangent_at ----
test_that("ob_ngon tangent_at", {
  sq <- ob_ngon(n = 4, radius = 1, angle = 0)
  tl <- sq@tangent_at(degree(0))
  expect_s3_class(tl, "ggdiagram::ob_line")
  # at the east vertex, the tangent is the vertical line x = 1
  expect_equal(tl@xintercept, 1)
  expect_equal(tl@b, 0)
})

# style ----
test_that("ob_ngon style", {
  ng <- ob_ngon(
    n = 5,
    radius = 2,
    color = "red",
    fill = "blue",
    linewidth = 1.5,
    alpha = 0.7,
    linetype = 3
  )
  expect_equal(ng@color, "red")
  expect_equal(ng@fill, "blue")
  expect_equal(ng@linewidth, 1.5)
  expect_equal(ng@alpha, 0.7)
  expect_equal(ng@linetype, 3)

  sty <- ng@style
  expect_s3_class(sty, "ggdiagram::ob_style")
  expect_equal(sty@color, "red")
  expect_equal(sty@fill, "blue")

  ng@style <- ob_style(color = "green")
  expect_identical(ng@color, "green")
})

# label ----
test_that("ob_ngon label", {
  ng <- ob_ngon(n = 4, radius = 1, label = "Q")
  expect_s3_class(ng@label, "ggdiagram::ob_label")
  expect_equal(ng@label@label, "Q")
  # label placed at centroid (center)
  expect_equal(ng@label@center@x, ng@center@x, tolerance = 1e-6)
  expect_equal(ng@label@center@y, ng@center@y, tolerance = 1e-6)
})

# tibble ----
test_that("ob_ngon tibble", {
  tib <- ob_ngon(n = 4, radius = 2)@tibble
  expect_true("x" %in% colnames(tib))
  expect_true("y" %in% colnames(tib))
  expect_true("n" %in% colnames(tib))
  expect_true("radius" %in% colnames(tib))
  expect_true("angle" %in% colnames(tib))
})

# get_tibble ----
test_that("ob_ngon get_tibble", {
  gt <- get_tibble(ob_ngon(n = 4, radius = 1))
  expect_true("x" %in% colnames(gt))
  expect_true("y" %in% colnames(gt))
  expect_true("group" %in% colnames(gt))
  # n+1 rows per polygon (close the loop)
  expect_equal(nrow(gt), 5)

  # with styles
  gt2 <- get_tibble(ob_ngon(n = 3, radius = 2, color = "red", fill = "blue"))
  expect_true("color" %in% colnames(gt2))
  expect_true("fill" %in% colnames(gt2))

  # vertex_radius renamed to 'radius'
  gt3 <- get_tibble(ob_ngon(n = 3, radius = 1, vertex_radius = 0.05))
  expect_true("radius" %in% colnames(gt3))
})

# geom ----
test_that("ob_ngon geom", {
  # a triangle with vertices at 0, 120, and 240 degrees
  built <- built_data(ob_ngon()@geom())
  expect_equal(range(built$x), c(-0.5, 1))
  expect_equal(range(built$y), c(-sqrt(3) / 2, sqrt(3) / 2))
})

# subsetting ----
test_that("ob_ngon subsetting by index", {
  ng_v <- ob_ngon(
    center = ob_point(c(0, 1, 2), c(0, 0, 0)),
    n = c(3, 4, 5),
    radius = 1
  )
  sub <- ng_v[2]
  expect_equal(sub@length, 1)
  expect_equal(sub@n, 4)
  expect_equal(sub@center@x, 1)
})

test_that("ob_ngon subsetting by id", {
  ng_id <- ob_ngon(
    center = ob_point(c(0, 1, 2), c(0, 0, 0)),
    n = c(3, 4, 5),
    radius = 1,
    id = c("a", "b", "c")
  )
  sub <- ng_id["b"]
  expect_equal(sub@n, 4)
  expect_equal(sub@id, "b")
})

# data2shape round-trip ----
test_that("ob_ngon data2shape round-trip", {
  ng <- ob_ngon(n = 5, radius = 2, color = "red")
  tib <- ng@tibble
  ng_rt <- data2shape(tib, ob_ngon)
  expect_equal(ng_rt@n, ng@n)
  expect_equal(ng_rt@radius, ng@radius, tolerance = 1e-10)
  expect_equal(ng_rt@color, ng@color)
})

# vectorised construction ----
test_that("ob_ngon vectorised construction", {
  ng_v <- ob_ngon(
    center = ob_point(c(0, 2, 4), c(0, 0, 0)),
    n = c(3, 4, 5),
    radius = c(1, 1.5, 2)
  )
  expect_equal(ng_v@length, 3)
  expect_equal(ng_v@n, c(3, 4, 5))
  expect_equal(ng_v@radius, c(1, 1.5, 2))
  expect_equal(ng_v@center@x, c(0, 2, 4))
})

# connect ngons

test_that("ob_ngon connection", {
  skip_on_cran()
  ng1 <- ob_ngon(n = 4)
  ng2 <- ob_ngon(x = 5, n = 6)
  expect_identical(connect(ng1, ng2)@p2@x, 4)
  expect_identical(connect(ob_point(1, 0), ng2)@p2@x, 4)
  expect_identical(connect(ng1, ob_point(4, 0))@p1@x, 1)
  expect_identical(connect(ng1, ob_circle(x = 4, y = 0))@p2@x, 3)
  expect_identical(connect(ob_circle(x = -4, y = 0), ng1)@p2@x, -1)
})


# ── ob_intercept ──────────────────────────────────────────────────────────────

# construction ----
test_that("ob_intercept construction", {
  skip_on_cran()
  expect_s3_class(ob_intercept(), "ggdiagram::ob_intercept")

  # defaults
  ic <- ob_intercept()
  expect_equal(ic@center@x, 0)
  expect_equal(ic@center@y, 0)
  expect_equal(ic@width, 1)

  # custom
  ic2 <- ob_intercept(center = ob_point(1, 2), width = 2)
  expect_equal(ic2@center@x, 1)
  expect_equal(ic2@center@y, 2)
  expect_equal(ic2@width, 2)

  # x/y shortcut
  ic3 <- ob_intercept(x = 3, y = 4)
  expect_equal(ic3@center@x, 3)
  expect_equal(ic3@center@y, 4)

  ic4 <- ob_intercept(x = 3)
  expect_equal(ic4@center@y, 0)

  ic5 <- ob_intercept(y = 3, label = ob_label("a"))
  expect_equal(ic5@center@x, 0)

  ic6 <- ob_intercept(y = 3, label = ob_label(c("a", "b")))
  expect_identical(ic6@length, 2L)
})

# equilateral triangle geometry ----
test_that("ob_intercept vertex geometry", {
  ic <- ob_intercept(width = 1)
  r_expected <- 0.5 / cos(pi / 6) # width/2 / cos(30°)

  # all three vertices equidistant from center
  d_top <- sqrt(ic@top@x^2 + ic@top@y^2)
  d_left <- sqrt(ic@left@x^2 + ic@left@y^2)
  d_right <- sqrt(ic@right@x^2 + ic@right@y^2)
  expect_equal(d_top, r_expected, tolerance = 1e-6)
  expect_equal(d_left, r_expected, tolerance = 1e-6)
  expect_equal(d_right, r_expected, tolerance = 1e-6)

  # top vertex at (0, r), left/right symmetric about y-axis
  expect_equal(ic@top@x, 0, tolerance = 1e-6)
  expect_equal(ic@top@y, r_expected, tolerance = 1e-6)
  expect_equal(ic@left@x, -ic@right@x, tolerance = 1e-6)
  expect_equal(ic@left@y, ic@right@y, tolerance = 1e-6)
})

# polygon property ----
test_that("ob_intercept polygon property", {
  ic <- ob_intercept()
  poly <- ic@polygon
  expect_s3_class(poly, "ggdiagram::ob_polygon")
  expect_equal(poly@length, 1)
})

# bounding_box ----
test_that("ob_intercept bounding_box", {
  ic <- ob_intercept(width = 1)
  bb <- ic@bounding_box
  expect_s3_class(bb, "ggdiagram::ob_rectangle")
  expect_equal(bb@west@x, -0.5, tolerance = 1e-6)
  expect_equal(bb@east@x, 0.5, tolerance = 1e-6)
  expect_equal(bb@south@y, ic@left@y, tolerance = 1e-6)
  expect_equal(bb@north@y, 0.5 / cos(pi / 6), tolerance = 1e-6)
})

# style ----
test_that("ob_intercept style", {
  ic <- ob_intercept(color = "blue", fill = "red", linewidth = 1.2)
  expect_equal(ic@color, "blue")
  expect_equal(ic@fill, "red")
  expect_equal(ic@linewidth, 1.2)
})

# label ----
test_that("ob_intercept label", {
  ic <- ob_intercept(label = "T")
  expect_s3_class(ic@label, "ggdiagram::ob_label")
  expect_equal(ic@label@label, "T")
})

# geom ----
test_that("ob_intercept geom", {
  # an equilateral triangle of side 1, centered on the origin, point up
  built <- built_data(ob_intercept()@geom())
  expect_equal(range(built$x), c(-0.5, 0.5))
  expect_equal(range(built$y), c(-sqrt(3) / 6, sqrt(3) / 3))
})


# ── ob_reuleaux ───────────────────────────────────────────────────────────────

# construction ----
test_that("ob_reuleaux construction", {
  skip_on_cran()
  expect_s3_class(ob_reuleaux(), "ggdiagram::ob_reuleaux")

  # defaults
  rel <- ob_reuleaux()
  expect_equal(rel@n, 5L)
  expect_equal(rel@radius, 1)
  expect_equal(rel@center@x, 0)
  expect_equal(rel@center@y, 0)
  # default angle is 90 degrees
  expect_equal(rel@angle@degree, 90, tolerance = 1e-10)

  # custom
  rel2 <- ob_reuleaux(n = 3, radius = 2)

  expect_equal(rel2@n, 3L)
  expect_equal(rel2@radius, 2)
  expect_error(
    ob_reuleaux(vertex_radius = c(1, 2)),
    "The vertex_radius property must be of length 1."
  )
  expect_equal(unique(get_tibble(ob_reuleaux(vertex_radius = 1))$radius), 1)

  # five arcs through vertices on the unit circle, the first at 90 degrees
  built <- built_data(as.geom(ob_reuleaux()))
  expect_equal(max(built$y), 1)
  expect_equal(range(built$x), c(-cos(pi / 10), cos(pi / 10)))
})

# angles ----
test_that("ob_reuleaux central and inscribed angles", {
  skip_on_cran()
  rel5 <- ob_reuleaux(n = 5)
  expect_equal(rel5@central_angle@degree, 360 / 5, tolerance = 1e-10)
  expect_equal(rel5@inscribed_angle@degree, 180 / 5, tolerance = 1e-10)

  rel3 <- ob_reuleaux(n = 3)
  expect_equal(rel3@central_angle@degree, 120, tolerance = 1e-10)
  expect_equal(rel3@inscribed_angle@degree, 60, tolerance = 1e-10)

  expect_equal(rel3@angle_at(ob_point(0, 3)), radian(0.5 * pi))
  # the normal point is 1 unit out, on the line from the arc's center (the
  # opposite vertex) through the point
  p30 <- rel3@point_at(30)
  n30 <- rel3@normal_at(30)
  arc_center <- ob_polar(degree(210), 1)
  expect_equal(distance(n30, p30), 1)
  expect_equal(distance(p30, arc_center), rel3@arc_radius)
  expect_equal(distance(n30, arc_center), rel3@arc_radius + 1)
  # or as far as asked, out or in, by name or position
  for (k in c(3, 0.5, 0, -0.5)) {
    n <- rel3@normal_at(30, distance = k)
    expect_equal(distance(n, p30), abs(k))
    expect_equal(distance(n, arc_center), rel3@arc_radius + k)
    expect_equal(rel3@normal_at(30, k)@xy, n@xy)
  }
  # one distance for each angle
  expect_equal(
    distance(rel3@normal_at(c(30, 100), distance = 2:3), rel3@point_at(c(30, 100))),
    c(2, 3)
  )
  expect_equal(rel3@normal_at(30, distance = 2, color = "red")@color, "red")
  # so covariances follow their looseness
  top <- \(k) {
    ob_covariance(rel3, ob_reuleaux(ob_point(4, 0)), looseness = k)@bounding_box@north@y
  }
  expect_gt(top(2), top(1) + 0.5)
  expect_equal(rel3@arc_radius, sqrt(3))
  expect_equal(rel3@normal_at(degree(30))@xy, n30@xy)
  # at a point: the normal at that point's angle
  expect_equal(rel3@normal_at(ob_point(3, 3))@xy, rel3@normal_at(45)@xy)
  expect_equal(rel3@point_at(90), ob_point(0, 1), tolerance = 1e-06)

  rel4 <- ob_reuleaux(
    n = 3,
    label = ob_label(c("hello", "goodbye")),
    vertex_radius = 2,
    angle = -10
  )
  expect_identical(rel4@label@label, c("hello", "goodbye"))
})

# arcs ----
test_that("ob_reuleaux arcs", {
  rel <- ob_reuleaux(n = 5)
  arcs <- rel@arcs
  expect_s3_class(arcs, "ggdiagram::ob_arc")
  expect_equal(arcs@length, 5)

  rel3 <- ob_reuleaux(n = 3)
  expect_equal(rel3@arcs@length, 3)

  rel@arc_at(60)
})

# arc_radius ----
test_that("ob_reuleaux arc_radius", {
  # equilateral triangle: chord between two vertices is sqrt(3) * radius (for radius=1)
  rel3 <- ob_reuleaux(n = 3, radius = 1)
  expect_equal(rel3@arc_radius, sqrt(3), tolerance = 1e-6)
})

# chord_length ----
test_that("ob_reuleaux chord_length", {
  rel5 <- ob_reuleaux(n = 5, radius = 1)
  expected <- sqrt(2 * 1^2 * (1 - cos(rel5@inscribed_angle)))
  expect_equal(rel5@chord_length, expected, tolerance = 1e-6)

  # pentagon chord should equal phi - 1 = 0.618... (golden ratio minus 1)
  expect_equal(rel5@chord_length, (sqrt(5) - 1) / 2, tolerance = 1e-4)
})

# circumscribed ----
test_that("ob_reuleaux circumscribed", {
  rel <- ob_reuleaux(n = 5, radius = 2)
  circ <- rel@circumscribed
  expect_s3_class(circ, "ggdiagram::ob_circle")
  expect_equal(circ@radius, 2, tolerance = 1e-10)
})

# inscribed ----
test_that("ob_reuleaux inscribed", {
  rel <- ob_reuleaux(n = 5, radius = 1)
  ins <- rel@inscribed
  expect_s3_class(ins, "ggdiagram::ob_circle")
  # inscribed radius < radius
  expect_lt(ins@radius, rel@radius)
  # n=5: inscribed radius ≈ 0.902
  expect_equal(ins@radius, 0.902113, tolerance = 1e-4)
})

# circumference ----
test_that("ob_reuleaux circumference", {
  rel5 <- ob_reuleaux(n = 5, radius = 1)
  expect_gt(rel5@circumference, 0)
  # circumference = n * arc_length_per_arc
  expect_equal(rel5@circumference, sum(rel5@arcs@arc_length), tolerance = 1e-6)
})

# style ----
test_that("ob_reuleaux style", {
  rel <- ob_reuleaux(color = "blue", fill = "red", linewidth = 1.5)
  expect_equal(rel@color, "blue")
  expect_equal(rel@fill, "red")
  expect_equal(rel@linewidth, 1.5)

  sty <- rel@style
  expect_s3_class(sty, "ggdiagram::ob_style")
  expect_equal(sty@color, "blue")
})

# bounding_box ----
test_that("ob_reuleaux bounding_box", {
  rel <- ob_reuleaux(n = 5, radius = 1)
  bb <- rel@bounding_box
  expect_s3_class(bb, "ggdiagram::ob_rectangle")
  # bounding box must contain the shape
  expect_lte(bb@west@x, -0.9)
  expect_gte(bb@east@x, 0.9)
})

# geom ----
test_that("ob_reuleaux geom via as.geom", {
  expect_length(as.geom(ob_reuleaux(label = ob_label("hello"))), 2)
  built <- built_data(ob_reuleaux()@geom())
  expect_equal(range(built$x), c(-cos(pi / 10), cos(pi / 10)))
})

test_that("bound shapes without a style get the geom's defaults", {
  skip_on_cran()
  pts1 <- ob_point(c(0, 1, 1), c(0, 0, 1))
  pts2 <- ob_point(c(2, 3, 3), c(0, 0, 1))
  check_defaults <- function(x) {
    # one row per vertex, so compare the values used
    d <- get_tibble_defaults(x)
    expect_equal(unique(d$color), c("red", "black"))
    expect_equal(unique(d$linewidth), c(2, 0.5))
    built <- ggplot2::ggplot_build(ggplot2::ggplot() + x)$data[[1]]
    expect_false(anyNA(built$colour))
    expect_false(anyNA(built$linewidth))
  }
  # before, the second shape's color and linewidth were NA, so its outline
  # was not drawn
  check_defaults(bind(c(ob_polygon(pts1, color = "red", linewidth = 2), ob_polygon(pts2))))
  check_defaults(bind(c(ob_ngon(n = 5, color = "red", linewidth = 2), ob_ngon(n = 5, x = 3))))
  check_defaults(bind(c(ob_reuleaux(color = "red", linewidth = 2), ob_reuleaux(x = 3))))
  # ob_intercept uses the ob_ngon method
  expect_true(all(c("x", "y", "group") %in% names(get_tibble_defaults(ob_intercept()))))
  check_defaults(bind(c(ob_intercept(color = "red", linewidth = 2), ob_intercept(x = 3))))
})

test_that("intercepts can be bound, subset, and rebuilt from their tibble", {
  skip_on_cran()
  i <- ob_intercept(
    center = ob_point(c(0, 3), 0),
    width = c(1, 2),
    label = c("a", "b"),
    fill = "red",
    vertex_radius = 0.1,
    id = c("p", "q")
  )
  # the tibble holds the constructor's arguments
  expect_equal(
    names(i@tibble),
    c("x", "y", "width", "vertex_radius", "fill", "id")
  )
  expect_equal(i@tibble$width, c(1, 2))
  for (z in list(
    bind(c(i[1], i[2])),
    data2shape(i@tibble, ob_intercept),
    i[1:2]
  )) {
    expect_true(S7::S7_inherits(z, ob_intercept))
    expect_equal(z@width, c(1, 2))
    expect_equal(z@radius, i@radius)
    expect_equal(z@center@xy, i@center@xy)
    expect_equal(z@fill, c("red", "red"))
    expect_equal(z@vertex_radius, 0.1)
    expect_equal(z@id, c("p", "q"))
  }
  expect_equal(bind(c(i[1], i[2]))@label@label, c("a", "b"))
  q <- i["q"]
  expect_true(S7::S7_inherits(q, ob_intercept))
  expect_equal(q@width, 2)
  expect_equal(q@label@label, "b")
  expect_equal(q@top@xy, i@top[2]@xy)
  # drawn as triangles of the right size
  built <- built_data(i)
  expect_equal(length(unique(built$group)), 2L)
  g2 <- built[built$group == 2, ]
  expect_equal(max(g2$x) - min(g2$x), 2)
})

test_that("bind() and [ keep one vertex_radius shared by every shape", {
  pts1 <- ob_point(c(0, 1, 1), c(0, 0, 1))
  pts2 <- ob_point(c(3, 4, 4), c(0, 0, 1))
  shapes <- list(
    ob_polygon(list(pts1, pts2), vertex_radius = 0.1),
    ob_ngon(center = ob_point(c(0, 3), 0), vertex_radius = 0.1),
    ob_reuleaux(center = ob_point(c(0, 3), 0), vertex_radius = 0.1),
    ob_ngon(center = ob_point(c(0, 3), 0), vertex_radius = grid::unit(2, "mm"))
  )
  for (s in shapes) {
    expect_equal(s[1:2]@vertex_radius, s@vertex_radius)
  }
  # bind() of a unit vertex_radius fails earlier, in dplyr::bind_rows()
  # (see dev/priorities.md)
  for (s in shapes[1:3]) {
    expect_equal(bind(c(s[1], s[2]))@vertex_radius, s@vertex_radius)
  }
})

test_that("ob_array makes arrays of regular polygons", {
  skip_on_cran()
  a <- ob_array(ob_ngon(n = 5, color = "red", label = "N"), k = 3, sep = 0.5)
  expect_true(S7::S7_inherits(a, ob_ngon))
  expect_equal(a@length, 3)
  expect_equal(unique(a@n), 5)
  expect_equal(unique(a@color), "red")
  expect_equal(a@label@label, subscript("N", 1:3))
  # neighbors are `sep` apart, edge to edge
  bb <- purrr::map(unbind(a), \(s) s@bounding_box)
  expect_equal(bb[[2]]@west@x - bb[[1]]@east@x, 0.5)
  expect_equal(bb[[3]]@west@x - bb[[2]]@east@x, 0.5)
  built <- built_data(a)
  expect_equal(length(unique(built$group)), 3L)
  expect_equal(unique(as.character(built$colour)), "red")
  expect_error(
    ob_array(ob_ngon(x = 1:2)),
    "needs a shape of length 1, not 2",
    fixed = TRUE
  )
})

test_that("ob_array makes arrays of intercepts", {
  skip_on_cran()
  a <- ob_array(ob_intercept(width = 2, fill = "blue", label = "1"), k = 3)
  expect_true(S7::S7_inherits(a, ob_intercept))
  expect_equal(a@length, 3)
  expect_equal(a@width, rep(2, 3))
  expect_equal(a@fill, rep("blue", 3))
  expect_equal(a@label@label, subscript("1", 1:3))
  # centered on the original, with neighbors `sep` apart along the line
  # between their centers, as place() measures
  expect_equal(mean(a@center@x), 0)
  expect_equal(
    distance(a[1]@point_at(0), a[2]@point_at(180)),
    1
  )
})

test_that("ob_array makes arrays of Reuleaux polygons", {
  skip_on_cran()
  a <- ob_array(ob_reuleaux(n = 3, fill = "gold"), k = 3, sep = 0.5, where = "north")
  expect_true(S7::S7_inherits(a, ob_reuleaux))
  expect_equal(a@length, 3)
  expect_equal(unique(a@fill), "gold")
  # the copies are spread out (before, bind() put them all at the origin)
  expect_equal(length(unique(round(a@center@y, 6))), 3)
  expect_equal(unique(round(a@center@x, 6)), 0)
  built <- built_data(a)
  expect_equal(length(unique(built$group)), 3L)
  expect_equal(unique(as.character(built$fill)), "gold")
})

test_that("ob_reuleaux takes x and y, so bind() keeps positions", {
  expect_equal(ob_reuleaux(x = 2, y = 3)@center@xy, ob_point(2, 3)@xy)
  r <- ob_reuleaux()
  b <- bind(c(r, place(r, r, where = "north", sep = 0.5)))
  expect_equal(b@center@x, c(0, 0))
  expect_equal(b@center@y[1], 0)
  expect_gt(b@center@y[2], 2)
})

test_that("ob_array makes arrays of polygons", {
  skip_on_cran()
  tri <- ob_polygon(
    ob_point(c(0, 2, 1), c(0, 0, 2)),
    fill = "steelblue",
    label = "T"
  )
  a <- ob_array(tri, k = 3, sep = 0.5)
  expect_true(S7::S7_inherits(a, ob_polygon))
  expect_equal(a@length, 3)
  expect_equal(unique(a@fill), "steelblue")
  # the bounding boxes of neighbors are `sep` apart
  bb <- purrr::map(unbind(a), \(s) s@bounding_box)
  expect_equal(bb[[2]]@west@x - bb[[1]]@east@x, 0.5)
  expect_equal(bb[[3]]@west@x - bb[[2]]@east@x, 0.5)
  # each copy is the same shape, moved
  expect_equal(diff(a@p[[2]]@x), diff(tri@p[[1]]@x))
  # labels are numbered and move with their polygons
  expect_equal(a@label@label, subscript("T", 1:3))
  expect_equal(diff(a@label@center@x), c(2.5, 2.5))
  built <- built_data(a)
  expect_equal(length(unique(built$group)), 3L)
  expect_equal(range(built$x), c(-2.5, 4.5))
  expect_error(
    ob_array(bind(c(tri, tri))),
    "needs a shape of length 1, not 2",
    fixed = TRUE
  )
})

# vertex_radius as a number or a unit ----
# ggforce reads a plain `radius` as a fraction of the panel, which was big
# enough to erase small shapes. A number is now in plot units.
shape_radius <- function(obj, xlim = c(0, 2)) {
  p <- ggplot2::ggplot() +
    obj +
    ggplot2::coord_equal(xlim = xlim, ylim = xlim, expand = FALSE)
  ggplot2::layer_grob(p, 1)[[1]]$radius
}

test_that("a numeric vertex_radius is in plot units", {
  tri <- ob_point(c(0.5, 1.5, 1), c(0.5, 0.5, 1.5))
  r <- shape_radius(ob_polygon(tri, vertex_radius = 0.1))
  # 0.1 plot units on a panel 2 units wide is 0.05 of its width
  expect_true(grid::is.unit(r))
  expect_equal(grid::unitType(r), "npc")
  expect_equal(as.numeric(r), 0.05)
  # the same number on a panel 4 units wide is half as wide
  expect_equal(
    as.numeric(shape_radius(ob_polygon(tri, vertex_radius = 0.1), c(0, 4))),
    0.025
  )
  # regular polygons and Reuleaux polygons work the same way
  expect_equal(
    as.numeric(shape_radius(
      ob_ngon(ob_point(1, 1), n = 5, radius = 0.5, vertex_radius = 0.1)
    )),
    0.05
  )
  expect_equal(
    as.numeric(shape_radius(
      ob_reuleaux(ob_point(1, 1), n = 3, radius = 0.5, vertex_radius = 0.1)
    )),
    0.05
  )
})

test_that("a unit vertex_radius is passed on unchanged", {
  tri <- ob_point(c(0.5, 1.5, 1), c(0.5, 0.5, 1.5))
  r <- shape_radius(
    ob_polygon(tri, vertex_radius = grid::unit(3, "mm"))
  )
  expect_equal(grid::unitType(r), "mm")
  expect_equal(as.numeric(r), 3)
})

test_that("a polygon with a numeric vertex_radius is still drawn", {
  tri <- ob_point(c(0.5, 1.5, 1), c(0.5, 0.5, 1.5))
  p <- ggplot2::ggplot() +
    ob_polygon(tri, fill = "gold", vertex_radius = 0.1) +
    ggplot2::coord_equal(xlim = c(0, 2), ylim = c(0, 2), expand = FALSE)
  grob <- ggplot2::layer_grob(p, 1)[[1]]
  # makeContent() needs a viewport to convert units to mm
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  grid::pushViewport(grid::viewport(
    width = grid::unit(80, "mm"),
    height = grid::unit(80, "mm")
  ))
  content <- grid::makeContent(grob)
  # one rounded polygon, whose corners were cut: it has more than 3 vertices
  expect_s3_class(content, "polygon")
  expect_gt(length(content$x), 3)
})

test_that("ob_array() takes the shape's own arguments in ...", {
  skip_on_cran()
  ng <- ob_array(ob_ngon(), k = 3, n = 3:5, radius = c(1, 2, 3), angle = 30)
  expect_equal(ng@n, 3:5)
  expect_equal(ng@radius, c(1, 2, 3))
  expect_equal(c(ng@angle) * 360, rep(30, 3))
  ru <- ob_array(ob_reuleaux(), k = 3, n = c(3, 5, 7), radius = c(1, 2, 3))
  expect_equal(ru@n, c(3, 5, 7))
  expect_equal(ru@radius, c(1, 2, 3))
  it <- ob_array(ob_intercept(), k = 2, width = 2)
  expect_equal(it@width, c(2, 2))
})

test_that("bind() and ob_array() keep a vertex_radius given as a unit", {
  skip_on_cran()
  u <- grid::unit(2, "mm")
  pts <- ob_point(c(0, 1, 0), c(0, 0, 1))
  b <- bind(c(ob_polygon(pts, vertex_radius = u), ob_polygon(pts + ob_point(2, 0), vertex_radius = u)))
  expect_equal(length(b@p), 2)
  expect_equal(as.character(b@vertex_radius), "2mm")
  for (s in list(ob_ngon(vertex_radius = u), ob_reuleaux(vertex_radius = u), ob_star(vertex_radius = u))) {
    b <- bind(c(s, nudge(s, 3, 0)))
    expect_equal(b@length, 2)
    expect_equal(as.character(b@vertex_radius), "2mm")
    a <- ob_array(s, k = 3)
    expect_equal(a@length, 3)
    expect_equal(as.character(a@vertex_radius), "2mm")
  }
  # different corner radii cannot be combined, as for numbers
  expect_error(
    bind(c(ob_ngon(vertex_radius = u), ob_ngon(x = 3, vertex_radius = grid::unit(1, "mm")))),
    "length 1"
  )
  expect_error(bind(c(ob_ngon(vertex_radius = u), ob_ngon(x = 3))), "length 1")
})

test_that("ob_reuleaux() takes integer radii", {
  r <- ob_reuleaux(radius = 1:3)
  expect_equal(r@radius, 1:3)
  expect_equal(r@length, 3)
})

test_that("ob_reuleaux point_at is on the arcs of its sides", {
  for (n in c(3L, 4L, 5L)) {
    r <- ob_reuleaux(ob_point(1, 2), n = n, radius = 2, angle = 20)
    th <- c(-100, 0, 33, 90, 200, 359)
    p <- r@point_at(th)
    # in the direction asked for
    off <- (p - r@center)@theta@degree - th
    expect_equal((off + 180) %% 360 - 180, rep(0, 6), tolerance = 1e-8)
    # as far from the center of the side's arc as the arc is
    a <- r@arc_at(th)
    expect_equal(distance(p, a@center), a@radius)
    # the corners
    corners <- 20 + (seq_len(n) - 1) * 360 / n
    expect_equal(distance(r@point_at(corners), r@center), rep(2, n))
  }
  # one angle for each shape, or for all of them
  r <- ob_reuleaux(ob_point(0:1, 0), n = 3L, radius = c(1, 2), angle = 90)
  expect_equal(r@point_at(90)@xy, ob_point(0:1, 1:2)@xy)
  expect_equal(r@point_at(c(90, 270))@y, c(1, -2 * (sqrt(3) - 1)))
  # a missing angle gives a missing point, and styles are kept
  expect_equal(is.na(r[1]@point_at(c(0, NA))@x), c(FALSE, TRUE))
  expect_equal(r[1]@point_at(0, color = "red")@color, "red")
})

test_that("polygons are placed beside shapes, points, and polygons", {
  skip_on_cran()
  p <- ob_polygon(ob_point(c(0, 4, 4, 0), c(0, 0, 2, 2)), label = "P")
  cr <- ob_circle(ob_point(10, 1), radius = 1)
  # the gap is between the edges
  q <- place(p, cr, "right", sep = 1)
  expect_equal(range(q@p[[1]]@x), c(12, 16))
  expect_equal(c(q@label@center@xy), c(14, 1))
  expect_equal(range(place(p, ob_point(0, 0), "above", sep = 1)@p[[1]]@y), c(1, 3))
  expect_equal(range(place(p, p, "below", sep = 1)@p[[1]]@y), c(-3, -1))
  expect_equal(c(place(cr, p, "left", sep = 1)@center@xy), c(-2, 1))
  expect_equal(c(place(ob_point(0, 0), p, "right", sep = 1)@xy), c(5, 1))
  if (latex_available) {
    expect_equal(place(ob_latex("x", width = 1, height = 1), p, "right", sep = 1)@rectangle@center@x, 5.5)
  }
  # one for each direction
  two <- place(p, cr, c("left", "right"), sep = 1)
  expect_identical(two@length, 2L)
  expect_equal(two@center@x, c(6, 14))
})

test_that("connectors to polygons that are not convex are single", {
  skip_on_cran()
  u <- ob_polygon(ob_point(c(0, 6, 6, 5, 5, 1, 1, 0), c(0, 0, 4, 4, 1, 1, 4, 4)))
  # the center is in the opening
  s <- connect(ob_point(10, u@center@y), u)
  expect_identical(s@length, 1L)
  expect_equal(s@p2@x, 6)
  expect_equal(connect(u, ob_point(10, u@center@y))@p1@x, 6)
  expect_equal(connect(ob_circle(ob_point(3, 9)), u)@length, 1L)
  expect_equal(u@point_at(degree(0))@x, 6)
  # from above, nothing is between the point and the center
  expect_equal(connect(ob_point(3, 9), u)@length, 1L)
})
