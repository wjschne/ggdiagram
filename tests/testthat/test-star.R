# construction ----

test_that("ob_star() has defaults and stores its geometry", {
  s <- ob_star()
  expect_true(S7::S7_inherits(s, ob_star))
  expect_true(S7::S7_inherits(s, centerpoint))
  expect_equal(s@center@xy, ob_point(0, 0)@xy)
  expect_equal(s@n, 5)
  expect_equal(s@radius, 1)
  # the classic five-pointed star
  expect_equal(s@inner_radius, cospi(2 / 5) / cospi(1 / 5))
  expect_equal(c(s@angle) * 360, 90)
  expect_equal(s@length, 1)
})

test_that("ob_star() is vectorized and recycles its arguments", {
  s <- ob_star(ob_point(1:3, 0), n = 5:7, radius = 2)
  expect_equal(s@length, 3)
  expect_equal(s@n, 5:7)
  expect_equal(s@radius, rep(2, 3))
  # inner_radius defaults to the classic star of each radius and n
  r5 <- cospi(2 / 5) / cospi(1 / 5)
  expect_equal(ob_star(radius = c(1, 4))@inner_radius, c(1, 4) * r5)
  expect_equal(
    ob_star(n = 5:6)@inner_radius,
    c(r5, cospi(2 / 6) / cospi(1 / 6))
  )
  # a third of the radius when the classic ratio is not positive
  expect_equal(ob_star(n = 2:4, radius = 3)@inner_radius, c(1, 1, 1))
  expect_equal(ob_star(radius = 1:2, inner_radius = 0.3)@inner_radius, c(0.3, 0.3))
})

test_that("x and y override the center, and labels make stars", {
  s <- ob_star(x = 2, y = 3)
  expect_equal(s@center@xy, ob_point(2, 3)@xy)
  expect_equal(ob_star(x = 2)@center@xy, ob_point(2, 0)@xy)
  s <- ob_star(label = c("a", "b"))
  expect_equal(s@length, 2)
  expect_equal(s@label@label, c("a", "b"))
  expect_equal(ob_star(ob_point(1, 2), label = "a")@label@center@xy, ob_point(1, 2)@xy)
})

test_that("ob_star() checks n and inner_radius", {
  expect_error(ob_star(n = 1), "at least 2 points")
  expect_error(ob_star(inner_radius = 0), "must be positive")
})

test_that("ob_star() takes styles, with arguments winning over style (ARG-2a)", {
  s <- ob_star(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(s@fill, "gold")
  expect_equal(s@color, "blue")
  expect_equal(ob_star(linewidth = 2)@style@linewidth, 2)
  s@style <- ob_style(alpha = 0.5)
  expect_equal(s@alpha, 0.5)
  expect_equal(s@fill, "gold")
})

# geometry ----

test_that("vertices alternate between tips and notches", {
  s <- ob_star(ob_point(1, 1), n = 5, radius = 2, inner_radius = 0.5)
  v <- s@vertices
  expect_equal(v@length, 10)
  expect_equal(distance(v, s@center), rep(c(2, 0.5), 5))
  # the first tip points up; the vertices go counterclockwise
  expect_equal(v[1]@xy, ob_point(1, 3)@xy)
  expect_equal(c((v - s@center)@theta)[1:3] * 360, c(90, 126, 162))
  expect_equal(s@tips@xy, v[seq(1, 10, 2)]@xy)
})

test_that("area, perimeter, and side length match the polygon", {
  s <- ob_star(n = 6, radius = 2, inner_radius = 1)
  v <- s@vertices@xy
  shoelace <- abs(sum(
    v[, 1] * c(v[-1, 2], v[1, 2]) - c(v[-1, 1], v[1, 1]) * v[, 2]
  )) / 2
  expect_equal(s@area, shoelace)
  expect_equal(s@side_length, sqrt(4 + 1 - 4 * cos(pi / 6)))
  expect_equal(s@perimeter, sum(distance(s@segment)))
  expect_equal(s@segment@length, 12)
})

test_that("circumscribed, inscribed, bounding box, and polygon", {
  s <- ob_star(ob_point(1, 1), n = 4, radius = 2, inner_radius = 0.5)
  expect_equal(s@circumscribed@radius, 2)
  expect_equal(s@circumscribed@center@xy, s@center@xy)
  # the inscribed circle touches the edges
  r_in <- s@inscribed@radius
  expect_equal(distance(s@center, s@segment[1]@line), r_in)
  expect_lt(r_in, 0.5)
  bb <- s@bounding_box
  expect_equal(c(bb@width, bb@height), c(4, 4))
  expect_true(S7::S7_inherits(s@polygon, ob_polygon))
  expect_equal(s@polygon@p[[1]]@xy, s@vertices@xy)
})

# functions ----

test_that("point_at finds the edge at an angle, and the compass points", {
  s <- ob_star(n = 5, radius = 1, inner_radius = 0.5)
  # at a tip and at a notch
  expect_equal(s@point_at(90)@xy, ob_point(0, 1)@xy)
  expect_equal(s@point_at(126)@xy, ob_polar(degree(126), 0.5)@xy)
  # between them the point is on the edge
  p <- s@point_at(108)
  expect_equal(inside(p, s), 0)
  expect_equal(s@north@xy, ob_point(0, 1)@xy)
  expect_equal(inside(s@east, s), 0)
  expect_equal(s@point_at(c(90, 126))@length, 2)
  expect_equal(s@point_at(NA)@x, NA_real_)
  expect_equal(s@point_at(90, color = "red")@color, "red")
  expect_equal(c(s@angle_at(ob_point(0, 2))) * 360, 90)
})

test_that("normal_at and tangent_at are perpendicular to the edge", {
  s <- ob_star(n = 5, radius = 1, inner_radius = 0.5)
  p <- s@point_at(108)
  nrm <- s@normal_at(108, distance = 2)
  expect_equal(distance(p, nrm), 2)
  edge <- s@segment[1]
  # the edge from the first tip to the first notch, and the normal off it
  expect_equal(
    sum((nrm - p)@xy * (edge@p2 - edge@p1)@xy),
    0,
    tolerance = 1e-10
  )
  # outward, away from the center
  expect_gt(distance(nrm, s@center), distance(p, s@center))
  # at a vertex, straight out from the center
  expect_equal(s@normal_at(90)@xy, ob_point(0, 2)@xy)
  # a point gives the direction from the center
  expect_equal(s@normal_at(ob_point(0, 5))@xy, ob_point(0, 2)@xy)
  tl <- s@tangent_at(108)
  expect_equal(distance(p, tl), 0, tolerance = 1e-10)
  expect_equal(distance(edge@p1, tl), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside tells points inside, on, and outside a star", {
  s <- ob_star(n = 5, radius = 1, inner_radius = 0.5)
  p <- ob_point(c(0, 0, 0.8, 2, 0), c(0, 0.9, 0, 0, 1))
  expect_equal(inside(p, s), c(1, 1, -1, -1, 0))
  expect_error(inside(ob_point(1:3, 0), ob_star(ob_point(1:2, 0))), "same length")
})

test_that("intersection with lines, segments, circles, and arcs", {
  skip_on_cran()
  s <- ob_star(n = 5, radius = 1, inner_radius = 0.5)
  i <- intersection(ob_line(slope = 0, intercept = 0.2), s)
  expect_equal(i@length, 2)
  expect_equal(inside(i, s), c(0, 0))
  i <- intersection(ob_segment(ob_point(0, 0), ob_point(0, 3)), s)
  expect_equal(i@xy, ob_point(0, 1)@xy)
  i <- intersection(s, ob_circle(radius = 0.75))
  expect_equal(i@length, 10)
  expect_equal(distance(i, ob_point(0, 0)), rep(0.75, 10), tolerance = 1e-6)
  a <- ob_arc(radius = 0.75, start = 0, end = 180)
  i <- intersection(a, s)
  expect_equal(i@length, 6)
  expect_equal(distance(i, ob_point(0, 0)), rep(0.75, 6), tolerance = 1e-10)
})

# connect, place, and arrays ----

test_that("connect() meets stars at their edges", {
  s1 <- ob_star(ob_point(0, 0))
  s2 <- ob_star(ob_point(4, 0))
  k <- connect(s1, s2)
  expect_true(S7::S7_inherits(k, ob_segment))
  expect_equal(inside(k@p1, s1), 0)
  expect_equal(inside(k@p2, s2), 0)
  expect_equal(k@p1@y, 0)
  ka <- connect(s1, s2, arc_bend = 0.5)
  expect_equal(inside(ka@start_point, s1), 0)
  expect_equal(inside(ka@end_point, s2), 0)
  kp <- connect(s1, ob_point(0, 4))
  expect_equal(kp@p1@xy, ob_point(0, 1)@xy)
})

test_that("place() and ob_array() work with stars", {
  skip_on_cran()
  p <- place(ob_star(), ob_circle(), "right", sep = 1)
  expect_equal(p@center@y, 0)
  expect_equal(inside(ob_point(2, 0), p), 0)
  a <- ob_array(ob_star(n = 6, fill = "gold"), k = 3, sep = 0.5)
  expect_equal(a@length, 3)
  expect_equal(a@n, rep(6, 3))
  expect_equal(a@fill, rep("gold", 3))
  expect_equal(diff(a@center@x), rep(2 * ob_star(n = 6)@east@x + 0.5, 2))
  g <- ob_array(ob_star(), k = c(2, 3))
  expect_equal(g[2, 3]@id, "r2c3")
})

# moving, turning, and rescaling ----

test_that("nudge, rotate, and rescale move stars and their labels", {
  s <- ob_star(ob_point(1, 0), inner_radius = 0.3, label = "s")
  n <- nudge(s, 1, 2)
  expect_equal(n@center@xy, ob_point(2, 2)@xy)
  expect_equal(n@label@center@xy, ob_point(2, 2)@xy)
  r <- rotate(s, 90)
  expect_equal(r@center@xy, ob_point(0, 1)@xy)
  expect_equal(c(r@angle) * 360, 180)
  expect_equal(r@label@center@xy, ob_point(0, 1)@xy)
  rs <- rescale(s, 2, origin = ob_point(1, 2))
  expect_equal(rs@center@xy, ob_point(1, -2)@xy)
  expect_equal(c(rs@radius, rs@inner_radius), c(2, 0.6))
  expect_equal(rs@label@center@xy, ob_point(1, -2)@xy)
})

# subsetting and binding ----

test_that("[ subsets by position and id, and bind() combines stars", {
  s <- ob_star(ob_point(1:3, 0), n = 5:7, id = c("a", "b", "c"), label = c("A", "B", "C"))
  expect_equal(s[2]@n, 6)
  expect_equal(s["c"]@center@x, 3)
  expect_equal(s["c"]@label@label, "C")
  b <- bind(list(ob_star(id = "x"), ob_star(ob_point(3, 0), n = 8, id = "y")))
  expect_true(S7::S7_inherits(b, ob_star))
  expect_equal(b@n, c(5, 8))
  expect_equal(b["y"]@center@x, 3)
  expect_equal(unbind(b)[[2]]@n, 8)
})

# printing and drawing ----

test_that("get_tibble gives the drawn vertices", {
  s <- ob_star(ob_point(c(0, 5), 0), n = c(5, 6), fill = "gold")
  d <- get_tibble(s)
  expect_equal(nrow(d), 10 + 12)
  expect_equal(unique(d$group), 1:2)
  expect_equal(as.matrix(d[d$group == 1, c("x", "y")]), s[1]@vertices@xy, ignore_attr = TRUE)
  expect_equal(unique(d$fill), "gold")
  d <- get_tibble(ob_star(vertex_radius = 0.1))
  expect_equal(unique(d$radius), 0.1)
  expect_false(any(c("n", "inner_radius", "angle") %in% names(d)))
})

test_that("bound stars without a style get the geom's defaults", {
  expect_true(all(c("x", "y", "group") %in% names(get_tibble_defaults(ob_star()))))
  x <- bind(c(ob_star(color = "red", linewidth = 2), ob_star(x = 3)))
  d <- get_tibble_defaults(x)
  expect_equal(unique(d$color), c("red", "black"))
  expect_equal(unique(d$linewidth), c(2, 0.5))
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + x)$data[[1]]
  expect_false(anyNA(built$colour))
})

test_that("stars draw with labels, and print with their geometry", {
  s <- ob_star(label = "L", fill = "gold")
  g <- s@geom()
  expect_length(g, 2)
  b <- ggplot2::ggplot_build(ggdiagram() + s)
  expect_equal(nrow(b$data[[1]]), 10)
  expect_output(print(s), "inner_radius")
  expect_output(str(s), "inner_radius")
  expect_output(str(list(s)), "ob_star")
})

test_that("ob_array() takes the star's own arguments in ...", {
  skip_on_cran()
  a <- ob_star() |>
    ob_array(k = c(2, 4), sep = 0.7, inner_radius = rep(c(0.5, 0.25), each = 4))
  expect_equal(a@length, 8)
  expect_equal(a@inner_radius, rep(c(0.5, 0.25), each = 4))
  expect_equal(a@radius, rep(1, 8))
  a <- ob_array(ob_star(), k = 3, n = 5:7, radius = 2, angle = 0, vertex_radius = 0.1)
  expect_equal(a@n, 5:7)
  expect_equal(a@radius, rep(2, 3))
  expect_equal(c(a@angle) * 360, rep(0, 3))
  expect_equal(a@vertex_radius, 0.1)
})
