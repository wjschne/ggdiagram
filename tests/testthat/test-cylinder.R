# construction ----

test_that("ob_cylinder() has defaults and stores its geometry", {
  cy <- ob_cylinder()
  expect_true(S7::S7_inherits(cy, ob_cylinder))
  expect_true(S7::S7_inherits(cy, centerpoint))
  expect_equal(cy@center@xy, ob_point(0, 0)@xy)
  expect_equal(c(cy@width, cy@height), c(1, 1.5))
  # the ends default to a quarter of the width
  expect_equal(cy@cap_height, 0.25)
  expect_equal(c(cy@angle) * 360, 0)
  expect_equal(cy@n, 50)
  expect_equal(cy@length, 1)
})

test_that("ob_cylinder() is vectorized, and the default ends follow each width", {
  cy <- ob_cylinder(ob_point(1:3, 0), width = c(1, 2, 4))
  expect_equal(cy@length, 3)
  expect_equal(cy@cap_height, c(0.25, 0.5, 1))
  expect_equal(ob_cylinder(width = 1:2, cap_height = 0.3)@cap_height, c(0.3, 0.3))
  expect_equal(ob_cylinder(x = 2, y = 3)@center@xy, ob_point(2, 3)@xy)
  cy <- ob_cylinder(label = c("a", "b"))
  expect_equal(cy@length, 2)
  expect_equal(cy@label@center@xy, ob_point(c(0, 0), 0)@xy)
})

test_that("ob_cylinder() checks its geometry", {
  expect_error(ob_cylinder(width = 0), "must be positive")
  expect_error(ob_cylinder(cap_height = -1), "must be positive")
  expect_error(ob_cylinder(height = 1, cap_height = 2), "must not be more than")
  expect_error(ob_cylinder(n = 1), "at least 2")
})

test_that("ob_cylinder() takes styles, with arguments winning over style (ARG-2a)", {
  cy <- ob_cylinder(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(cy@fill, "gold")
  expect_equal(cy@color, "blue")
  cy@style <- ob_style(alpha = 0.5)
  expect_equal(cy@alpha, 0.5)
})

# geometry ----

test_that("the outline fills the box, and its area is exact", {
  cy <- ob_cylinder(ob_point(1, 2), width = 2, height = 3, cap_height = 0.5)
  bb <- cy@bounding_box
  expect_equal(c(bb@width, bb@height), c(2, 3))
  expect_equal(bb@center@xy, ob_point(1, 2)@xy)
  # the box less the corners outside the half ellipses
  expect_equal(cy@area, 2 * 2.5 + pi * 1 * 0.25)
  # the drawn outline comes close
  v <- cy@polygon@p[[1]]@xy
  shoelace <- abs(sum(
    v[, 1] * c(v[-1, 2], v[1, 2]) - c(v[-1, 1], v[1, 1]) * v[, 2]
  )) / 2
  expect_equal(shoelace, cy@area, tolerance = 1e-3)
  # turned on its side, the box turns too
  bb <- ob_cylinder(width = 2, height = 3, angle = 90)@bounding_box
  expect_equal(c(bb@width, bb@height), c(3, 2))
})

test_that("the rim is the front half of the top end", {
  cy <- ob_cylinder(width = 2, height = 3, cap_height = 0.5, n = 11)
  r <- cy@rim
  expect_true(S7::S7_inherits(r, ob_path))
  p <- r@p[[1]]
  expect_equal(p@length, 11)
  expect_equal(range(p@x), c(-1, 1))
  # from the sides' tops down to the front of the top ellipse
  expect_equal(range(p@y), c(1, 1.25))
  expect_equal(min(p@y), 1.25 - 0.25)
})

# functions ----

test_that("point_at and the compass points are on the edge", {
  cy <- ob_cylinder(width = 2, height = 3, cap_height = 0.5)
  expect_equal(cy@north@xy, ob_point(0, 1.5)@xy)
  expect_equal(cy@south@xy, ob_point(0, -1.5)@xy)
  expect_equal(cy@east@xy, ob_point(1, 0)@xy)
  # a ray at 45 degrees meets the side
  expect_equal(cy@northeast@xy, ob_point(1, 1)@xy)
  expect_equal(inside(cy@point_at(seq(0, 350, 10)), cy), rep(0, 36))
  expect_equal(cy@point_at(c(0, NA))@x, c(1, NA))
  expect_equal(cy@point_at(0, color = "red")@color, "red")
  # turned
  expect_equal(
    ob_cylinder(width = 2, height = 3, angle = 90)@west@xy,
    ob_point(-1.5, 0)@xy
  )
})

test_that("normal_at and tangent_at are perpendicular to the edge", {
  cy <- ob_cylinder(width = 2, height = 3, cap_height = 0.5)
  expect_equal(cy@normal_at(0, distance = 1)@xy, ob_point(2, 0)@xy)
  expect_equal(cy@normal_at(90, distance = 2)@xy, ob_point(0, 3.5)@xy)
  # on an end, along the gradient of its ellipse
  p <- cy@point_at(80)
  nrm <- cy@normal_at(80, distance = 1)
  expect_equal(distance(p, nrm), 1)
  q <- p - ob_point(0, 1.25)
  g <- c(q@x / 1^2, q@y / 0.25^2)
  expect_equal(c((nrm - p)@xy), g / sqrt(sum(g^2)))
  tl <- cy@tangent_at(80)
  expect_equal(distance(p, tl), 0, tolerance = 1e-10)
  expect_equal(sum((nrm - p)@xy * c(tl@b, -tl@a)), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside tells points inside, on, and outside a cylinder", {
  cy <- ob_cylinder(width = 2, height = 3, cap_height = 0.5)
  p <- ob_point(c(0, 0, 0, 1.1, 0.99, 1), c(0, 1.5, 1.6, 0, 1.4, 0.5))
  expect_equal(inside(p, cy), c(1, 0, -1, -1, -1, 0))
  expect_equal(inside(ob_point(0, 1.4), rotate(cy, 90)), -1)
  expect_error(inside(ob_point(1:3, 0), ob_cylinder(ob_point(1:2, 0))), "same length")
})

test_that("intersection with lines, segments, and other shapes", {
  skip_on_cran()
  cy <- ob_cylinder(width = 2, height = 3, cap_height = 0.5)
  i <- intersection(ob_line(slope = 0, intercept = 1.3), cy)
  # y = 1.3 crosses the top end, centered at 1.25 with radii 1 and 0.25
  expect_equal(sort(i@x), c(-1, 1) * sqrt(1 - (0.05 / 0.25)^2))
  expect_equal(inside(i, cy), c(0, 0))
  i <- intersection(ob_segment(ob_point(-3, 0), ob_point(3, 0)), cy)
  expect_equal(sort(i@x), c(-1, 1))
  expect_equal(intersection(ob_segment(ob_point(-3, 5), ob_point(3, 5)), cy)@length, 0)
  i <- intersection(cy, ob_circle(radius = 1.2))
  expect_equal(distance(i, ob_point(0, 0)), rep(1.2, 4), tolerance = 1e-6)
  i <- intersection(ob_block_arrow(width = 6), cy)
  expect_equal(i@length, 4)
  expect_equal(inside(i, cy), rep(0, 4))
})

# connect and arrays ----

test_that("connect() meets cylinders at their edges", {
  k <- connect(ob_cylinder(), ob_cylinder(ob_point(4, 0)))
  expect_equal(k@p1@xy, ob_point(0.5, 0)@xy)
  expect_equal(k@p2@xy, ob_point(3.5, 0)@xy)
  k <- connect(ob_cylinder(), ob_cylinder(ob_point(0, -4)))
  expect_equal(k@p1@xy, ob_point(0, -0.75)@xy)
})

test_that("ob_array() makes rows of cylinders and takes their arguments", {
  skip_on_cran()
  a <- ob_array(ob_cylinder(fill = "gold"), k = 3, sep = 0.5)
  expect_equal(a@length, 3)
  expect_equal(diff(a@center@x), rep(1.5, 2))
  expect_equal(a@fill, rep("gold", 3))
  a <- ob_array(ob_cylinder(), k = 2, cap_height = c(0.2, 0.4))
  expect_equal(a@cap_height, c(0.2, 0.4))
})

# moving, turning, mirroring, and rescaling ----

test_that("rotate, rescale, reflect, and stretch keep cylinders", {
  skip_on_cran()
  cy <- ob_cylinder(ob_point(1, 0), label = "c")
  r <- rotate(cy, 90)
  expect_equal(r@center@xy, ob_point(0, 1)@xy)
  expect_equal(c(r@angle) * 360, 90)
  rs <- rescale(cy, 2, origin = ob_point(1, 2))
  expect_equal(rs@center@xy, ob_point(1, -2)@xy)
  expect_equal(c(rs@width, rs@height, rs@cap_height), c(2, 3, 0.5))
  expect_equal(rs@label@center@xy, ob_point(1, -2)@xy)
  # a mirror flips the rim to the end its image points to
  h <- reflect(cy, ob_line(slope = 0, intercept = 0))
  expect_equal((c(h@angle) * 360) %% 360, 180)
  expect_equal(h@rim@p[[1]]@y, -cy@rim@p[[1]]@y, tolerance = 1e-12)
  v <- reflect(cy, ob_line(xintercept = 0))
  expect_equal((c(v@angle) * 360) %% 360, 0)
  expect_equal(v@center@xy, ob_point(-1, 0)@xy)
  s <- stretch(cy, 2, -2)
  expect_true(S7::S7_inherits(s, ob_cylinder))
  expect_equal(c(s@width, s@height), c(2, 3))
  expect_equal((c(s@angle) * 360) %% 360, 180)
  s <- stretch(cy, 2, 1)
  expect_true(S7::S7_inherits(s, ob_polygon))
})

# subsetting and binding ----

test_that("[ subsets by position and id, and bind() combines cylinders", {
  cy <- ob_cylinder(
    ob_point(1:3, 0),
    cap_height = c(0.1, 0.2, 0.3),
    id = c("a", "b", "c"),
    label = c("A", "B", "C")
  )
  expect_equal(cy["b"]@cap_height, 0.2)
  expect_equal(cy[3]@label@label, "C")
  b <- bind(list(ob_cylinder(id = "x"), ob_cylinder(ob_point(3, 0), width = 2, id = "y")))
  expect_true(S7::S7_inherits(b, ob_cylinder))
  expect_equal(b@width, c(1, 2))
  expect_equal(b@cap_height, c(0.25, 0.5))
})

# printing and drawing ----

test_that("get_tibble gives the drawn outline", {
  cy <- ob_cylinder(ob_point(c(0, 5), 0), n = c(10, 20), fill = "gold")
  d <- get_tibble(cy)
  expect_equal(nrow(d), 20 + 40)
  expect_equal(
    as.matrix(d[d$group == 1, c("x", "y")]),
    cy[1]@polygon@p[[1]]@xy,
    ignore_attr = TRUE
  )
  expect_false(any(c("width", "cap_height", "n", "angle") %in% names(d)))
})

test_that("cylinders draw an outline, a rim, and a label", {
  skip_on_cran()
  cy <- ob_cylinder(label = "L", fill = "gold")
  g <- cy@geom()
  expect_length(g, 3)
  b <- ggplot2::ggplot_build(ggdiagram() + cy)
  expect_equal(nrow(b$data[[1]]), 100)
  # the rim, black when no color is set
  expect_equal(nrow(b$data[[2]]), 50)
  expect_equal(unique(b$data[[2]]$colour), "black")
  b <- ggplot2::ggplot_build(ggdiagram() + ob_cylinder(color = "red", linewidth = 2))
  expect_equal(unique(b$data[[2]]$colour), "red")
  expect_equal(unique(b$data[[2]]$linewidth), 2)
  # no border, no rim
  expect_length(ob_cylinder(color = NA)@geom(), 1)
  expect_output(print(cy), "cap_height")
  expect_output(str(cy), "cap_height")
  expect_output(str(list(cy)), "ob_cylinder")
})
