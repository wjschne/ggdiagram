# construction ----

test_that("ob_trapezoid() has defaults and stores its geometry", {
  tz <- ob_trapezoid()
  expect_true(S7::S7_inherits(tz, ob_trapezoid))
  expect_true(S7::S7_inherits(tz, centerpoint))
  expect_equal(tz@center@xy, ob_point(0, 0)@xy)
  expect_equal(c(tz@width, tz@height), c(2, 1))
  expect_equal(c(tz@left_angle, tz@right_angle), c(60, 60))
  expect_equal(c(tz@angle) * 360, 0)
  expect_equal(tz@length, 1)
})

test_that("ob_trapezoid() is vectorized and recycles its arguments", {
  tz <- ob_trapezoid(ob_point(1:3, 0), width = 3, left_angle = c(60, 90, 120))
  expect_equal(tz@length, 3)
  expect_equal(tz@width, rep(3, 3))
  expect_equal(tz@left_angle, c(60, 90, 120))
  expect_equal(tz@right_angle, rep(60, 3))
  # angles may be given as ob_angle objects
  expect_equal(ob_trapezoid(left_angle = degree(75))@left_angle, 75)
})

test_that("x and y override the center, and labels make trapezoids", {
  expect_equal(ob_trapezoid(x = 2, y = 3)@center@xy, ob_point(2, 3)@xy)
  expect_equal(ob_trapezoid(x = 2)@center@xy, ob_point(2, 0)@xy)
  tz <- ob_trapezoid(label = c("a", "b"))
  expect_equal(tz@length, 2)
  expect_equal(tz@label@label, c("a", "b"))
  expect_equal(
    ob_trapezoid(ob_point(1, 2), label = "a")@label@center@xy,
    ob_point(1, 2)@xy
  )
})

test_that("ob_trapezoid() checks its geometry", {
  expect_error(ob_trapezoid(width = 0), "must be positive")
  expect_error(ob_trapezoid(height = -1), "must be positive")
  expect_error(ob_trapezoid(left_angle = 180), "between 0 and 180")
  expect_error(ob_trapezoid(right_angle = 0), "between 0 and 180")
  # 60-degree sides 2 high cross before they reach the top of a base of 1
  expect_error(ob_trapezoid(width = 1, height = 2), "cross below its top")
  # a top of length 0 (a triangle) is allowed
  h <- sqrt(3)
  expect_equal(ob_trapezoid(width = 2, height = h)@top_width, 0, tolerance = 1e-12)
})

test_that("ob_trapezoid() takes styles, with arguments winning over style (ARG-2a)", {
  tz <- ob_trapezoid(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(tz@fill, "gold")
  expect_equal(tz@color, "blue")
  tz@style <- ob_style(alpha = 0.5)
  expect_equal(tz@alpha, 0.5)
  expect_equal(tz@fill, "gold")
})

test_that("ob_parallelogram() is a trapezoid with parallel sides", {
  p <- ob_parallelogram(width = 3, height = 1)
  expect_true(S7::S7_inherits(p, ob_trapezoid))
  expect_equal(c(p@left_angle, p@right_angle), c(60, 120))
  expect_equal(p@top_width, 3)
  v <- p@vertices
  # the sides are parallel and lean right
  expect_equal((v[3] - v[2])@xy, (v[4] - v[1])@xy)
  expect_gt(v[4]@x, v[1]@x)
  expect_equal(ob_parallelogram(right_angle = 90)@right_angle, 90)
})

# geometry ----

test_that("vertices go counterclockwise from the bottom left", {
  tz <- ob_trapezoid(ob_point(1, 1), width = 3, height = 1)
  d <- 1 / tan(pi / 3)
  expect_equal(
    tz@vertices@xy,
    ob_point(
      1 + c(-1.5, 1.5, 1.5 - d, -1.5 + d),
      1 + c(-0.5, -0.5, 0.5, 0.5)
    )@xy
  )
  expect_equal(tz@top_width, 3 - 2 * d)
  # the center is the middle of the line halfway up
  m <- midpoint(tz@vertices[1], tz@vertices[4])
  m2 <- midpoint(tz@vertices[2], tz@vertices[3])
  expect_equal(midpoint(m, m2)@xy, tz@center@xy)
  # a right angle makes a vertical side
  r <- ob_trapezoid(right_angle = 90)
  expect_equal(r@vertices[2]@x, r@vertices[3]@x)
})

test_that("area, perimeter, bounding box, and polygon match the corners", {
  tz <- ob_trapezoid(width = 3, height = 1.5, left_angle = 70, right_angle = 50)
  v <- tz@vertices@xy
  shoelace <- abs(sum(
    v[, 1] * c(v[-1, 2], v[1, 2]) - c(v[-1, 1], v[1, 1]) * v[, 2]
  )) / 2
  expect_equal(tz@area, shoelace)
  expect_equal(tz@perimeter, sum(distance(tz@segment)))
  expect_equal(tz@segment@length, 4)
  expect_equal(tz@bounding_box@height, 1.5)
  expect_equal(tz@bounding_box@width, diff(range(v[, 1])))
  expect_true(S7::S7_inherits(tz@polygon, ob_polygon))
  expect_equal(tz@polygon@p[[1]]@xy, tz@vertices@xy)
})

# functions ----

test_that("point_at finds the edge at an angle, and the compass points", {
  tz <- ob_trapezoid(width = 3, height = 1)
  expect_equal(tz@north@xy, ob_point(0, 0.5)@xy)
  expect_equal(tz@south@xy, ob_point(0, -0.5)@xy)
  # east is on the right side, halfway up
  expect_equal(tz@east@xy, ob_point(1.5 - 0.5 / tan(pi / 3), 0)@xy)
  expect_equal(inside(tz@point_at(c(20, 160, 250)), tz), c(0, 0, 0))
  expect_equal(tz@point_at(NA)@x, NA_real_)
  expect_equal(tz@point_at(90, color = "red")@color, "red")
  expect_equal(c(tz@angle_at(ob_point(0, 2))) * 360, 90)
})

test_that("normal_at and tangent_at are perpendicular to the edge", {
  tz <- ob_trapezoid(width = 3, height = 1)
  p <- tz@point_at(0)
  nrm <- tz@normal_at(0, distance = 2)
  expect_equal(distance(p, nrm), 2)
  edge <- tz@segment[2]
  expect_equal(sum((nrm - p)@xy * (edge@p2 - edge@p1)@xy), 0, tolerance = 1e-10)
  expect_gt(distance(nrm, tz@center), distance(p, tz@center))
  # at the top, straight up
  expect_equal(tz@normal_at(90)@xy, ob_point(0, 1.5)@xy)
  expect_equal(tz@normal_at(ob_point(0, 5))@xy, ob_point(0, 1.5)@xy)
  tl <- tz@tangent_at(0)
  expect_equal(distance(p, tl), 0, tolerance = 1e-10)
  expect_equal(distance(edge@p1, tl), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside tells points inside, on, and outside a trapezoid", {
  tz <- ob_trapezoid(width = 3, height = 1)
  p <- ob_point(c(0, 1.4, 1.4, 0, 3), c(0, -0.4, 0.4, 0.5, 0))
  expect_equal(inside(p, tz), c(1, 1, -1, 0, -1))
  expect_error(
    inside(ob_point(1:3, 0), ob_trapezoid(ob_point(1:2, 0))),
    "same length"
  )
})

test_that("intersection with lines, segments, and circles", {
  skip_on_cran()
  tz <- ob_trapezoid(width = 3, height = 1)
  i <- intersection(ob_line(slope = 0, intercept = 0), tz)
  expect_equal(sort(i@x), c(-1, 1) * tz@east@x)
  i <- intersection(ob_segment(ob_point(0, 0), ob_point(0, 3)), tz)
  expect_equal(i@xy, ob_point(0, 0.5)@xy)
  i <- intersection(tz, ob_circle(radius = 0.75))
  expect_equal(distance(i, ob_point(0, 0)), rep(0.75, i@length), tolerance = 1e-6)
  expect_equal(i@length, 4)
})

# connect, place, and arrays ----

test_that("connect() meets trapezoids at their edges", {
  t1 <- ob_trapezoid(ob_point(0, 0))
  t2 <- ob_parallelogram(ob_point(0, -3))
  k <- connect(t1, t2)
  expect_equal(k@p1@xy, ob_point(0, -0.5)@xy)
  expect_equal(k@p2@xy, ob_point(0, -2.5)@xy)
  k <- connect(t1, ob_trapezoid(ob_point(4, 0)))
  expect_equal(inside(k@p1, t1), 0)
})

test_that("place() and ob_array() work with trapezoids", {
  skip_on_cran()
  p <- place(ob_trapezoid(), ob_circle(), "below", sep = 1)
  expect_equal(p@north@y, -2)
  a <- ob_array(ob_trapezoid(fill = "gold"), k = 3, sep = 0.5, where = "south")
  expect_equal(a@length, 3)
  expect_equal(a@fill, rep("gold", 3))
  expect_equal(diff(a@center@y), rep(-1.5, 2))
  g <- ob_array(ob_trapezoid(), k = c(2, 3))
  expect_equal(g[2, 3]@id, "r2c3")
  a <- ob_array(ob_trapezoid(), k = 2, left_angle = c(60, 90))
  expect_equal(a@left_angle, c(60, 90))
})

# moving, turning, mirroring, and rescaling ----

test_that("nudge, rotate, and rescale move trapezoids and their labels", {
  tz <- ob_trapezoid(ob_point(1, 0), label = "t")
  n <- nudge(tz, 1, 2)
  expect_equal(n@center@xy, ob_point(2, 2)@xy)
  expect_equal(n@label@center@xy, ob_point(2, 2)@xy)
  r <- rotate(tz, 90)
  expect_equal(r@center@xy, ob_point(0, 1)@xy)
  expect_equal(c(r@angle) * 360, 90)
  expect_equal(
    r@vertices@xy,
    rotate(tz@vertices, 90)@xy
  )
  rs <- rescale(tz, 2, origin = ob_point(1, 2))
  expect_equal(rs@center@xy, ob_point(1, -2)@xy)
  expect_equal(c(rs@width, rs@height), c(4, 2))
  expect_equal(rs@label@center@xy, ob_point(1, -2)@xy)
})

test_that("reflect() mirrors a trapezoid, swapping its left and right angles", {
  tz <- ob_trapezoid(ob_point(1, 1), left_angle = 90, right_angle = 60, angle = 10)
  for (m in list(ob_line(xintercept = 2), ob_line(slope = 1, intercept = -1))) {
    rf <- reflect(tz, m)
    expect_true(S7::S7_inherits(rf, ob_trapezoid))
    expect_equal(c(rf@left_angle, rf@right_angle), c(60, 90))
    expect_equal(
      rf@vertices[c(2, 1, 4, 3)]@xy,
      reflect(tz@vertices, m)@xy,
      tolerance = 1e-10
    )
  }
  # through a point: turned half around, not mirrored
  rp <- reflect(tz, ob_point(0, 0))
  expect_equal(c(rp@left_angle, rp@right_angle), c(90, 60))
  expect_equal(rp@vertices@xy, -tz@vertices@xy)
})

test_that("stretch() keeps trapezoids under similar maps, and makes polygons otherwise", {
  tz <- ob_trapezoid(left_angle = 80, right_angle = 50)
  s <- stretch(tz, 2, 2)
  expect_true(S7::S7_inherits(s, ob_trapezoid))
  expect_equal(s@vertices@xy, 2 * tz@vertices@xy)
  s <- stretch(tz, -1, 1)
  expect_true(S7::S7_inherits(s, ob_trapezoid))
  expect_equal(sort(s@vertices@x), sort(-tz@vertices@x))
  s <- stretch(tz, 2, 1)
  expect_true(S7::S7_inherits(s, ob_polygon))
  expect_equal(s@p[[1]]@x, 2 * tz@vertices@x)
})

# subsetting and binding ----

test_that("[ subsets by position and id, and bind() combines trapezoids", {
  tz <- ob_trapezoid(
    ob_point(1:3, 0),
    left_angle = c(60, 70, 80),
    id = c("a", "b", "c"),
    label = c("A", "B", "C")
  )
  expect_equal(tz[2]@left_angle, 70)
  expect_equal(tz["c"]@center@x, 3)
  expect_equal(tz["c"]@label@label, "C")
  b <- bind(list(ob_trapezoid(id = "x"), ob_parallelogram(ob_point(3, 0), id = "y")))
  expect_true(S7::S7_inherits(b, ob_trapezoid))
  expect_equal(b@right_angle, c(60, 120))
  expect_equal(b["y"]@center@x, 3)
  expect_equal(unbind(b)[[2]]@right_angle, 120)
})

# printing and drawing ----

test_that("get_tibble gives the drawn vertices", {
  tz <- ob_trapezoid(ob_point(c(0, 5), 0), left_angle = c(60, 90), fill = "gold")
  d <- get_tibble(tz)
  expect_equal(nrow(d), 8)
  expect_equal(unique(d$group), 1:2)
  expect_equal(
    as.matrix(d[d$group == 2, c("x", "y")]),
    tz[2]@vertices@xy,
    ignore_attr = TRUE
  )
  expect_equal(unique(d$fill), "gold")
  d <- get_tibble(ob_trapezoid(vertex_radius = 0.1))
  expect_equal(unique(d$radius), 0.1)
  expect_false(any(c("width", "height", "left_angle", "angle") %in% names(d)))
})

test_that("bound trapezoids without a style get the geom's defaults", {
  x <- bind(c(ob_trapezoid(color = "red", linewidth = 2), ob_trapezoid(x = 3)))
  d <- get_tibble_defaults(x)
  expect_equal(unique(d$color), c("red", "black"))
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + x)$data[[1]]
  expect_false(anyNA(built$colour))
})

test_that("trapezoids draw with labels, and print with their geometry", {
  tz <- ob_trapezoid(label = "L", fill = "gold")
  expect_length(tz@geom(), 2)
  b <- ggplot2::ggplot_build(ggdiagram() + tz)
  expect_equal(nrow(b$data[[1]]), 4)
  expect_output(print(tz), "left_angle")
  expect_output(str(tz), "left_angle")
  expect_output(str(list(tz)), "ob_trapezoid")
})
