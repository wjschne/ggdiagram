# construction ----

test_that("ob_block_arrow() has defaults and stores its geometry", {
  a <- ob_block_arrow()
  expect_true(S7::S7_inherits(a, ob_block_arrow))
  expect_true(S7::S7_inherits(a, centerpoint))
  expect_equal(a@center@xy, ob_point(0, 0)@xy)
  expect_equal(c(a@width, a@height), c(2, 1))
  # head and shaft default to half the height: a right angle at the tip
  expect_equal(c(a@head_length, a@shaft_height), c(0.5, 0.5))
  expect_equal(c(a@angle) * 360, 0)
  expect_equal(a@heads, 1)
  expect_equal(a@length, 1)
})

test_that("ob_block_arrow() is vectorized, and defaults follow each height", {
  a <- ob_block_arrow(ob_point(1:3, 0), height = c(1, 2, 3), heads = c(1, 2, 1))
  expect_equal(a@length, 3)
  expect_equal(a@head_length, c(0.5, 1, 1.5))
  expect_equal(a@shaft_height, c(0.5, 1, 1.5))
  expect_equal(a@heads, c(1, 2, 1))
  a <- ob_block_arrow(width = 4, head_length = 1, shaft_height = 0.3)
  expect_equal(c(a@head_length, a@shaft_height), c(1, 0.3))
})

test_that("x and y override the center, and labels make arrows", {
  expect_equal(ob_block_arrow(x = 2, y = 3)@center@xy, ob_point(2, 3)@xy)
  a <- ob_block_arrow(label = c("a", "b"))
  expect_equal(a@length, 2)
  expect_equal(a@label@label, c("a", "b"))
  expect_equal(
    ob_block_arrow(ob_point(1, 2), label = "a")@label@center@xy,
    ob_point(1, 2)@xy
  )
})

test_that("ob_block_arrow() checks its geometry", {
  expect_error(ob_block_arrow(heads = 3), "must be 1 or 2")
  expect_error(ob_block_arrow(width = 0), "must be positive")
  expect_error(ob_block_arrow(shaft_height = -1), "must be positive")
  expect_error(ob_block_arrow(shaft_height = 2), "must not be more than")
  expect_error(
    ob_block_arrow(width = 1, heads = 2, head_length = 0.6),
    "longer than the arrow"
  )
  # heads that fill the whole width are allowed
  expect_equal(ob_block_arrow(width = 1, heads = 2)@area, 0.5)
})

test_that("ob_block_arrow() takes styles, with arguments winning over style (ARG-2a)", {
  a <- ob_block_arrow(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(a@fill, "gold")
  expect_equal(a@color, "blue")
  a@style <- ob_style(alpha = 0.5)
  expect_equal(a@alpha, 0.5)
})

test_that("ob_double_arrow() is a block arrow with two heads", {
  d <- ob_double_arrow(width = 3)
  expect_true(S7::S7_inherits(d, ob_block_arrow))
  expect_equal(d@heads, 2)
  expect_equal(d@vertices@length, 10)
  expect_equal(ob_double_arrow(heads = 1)@heads, 1)
})

# geometry ----

test_that("vertices outline the shaft and heads, counterclockwise", {
  a <- ob_block_arrow(ob_point(1, 1), width = 3, height = 1)
  expect_equal(
    a@vertices@xy,
    ob_point(
      1 + c(-1.5, 1, 1, 1.5, 1, 1, -1.5),
      1 + c(-0.25, -0.25, -0.5, 0, 0.5, 0.25, 0.25)
    )@xy
  )
  expect_equal(a@tips@xy, ob_point(2.5, 1)@xy)
  d <- ob_double_arrow(width = 3, height = 1)
  expect_equal(d@tips@xy, ob_point(c(1.5, -1.5), 0)@xy)
  expect_equal(d@vertices[1]@xy, ob_point(-1.5, 0)@xy)
  # the box is width by height, as for a rectangle
  expect_equal(a@bounding_box@width, 3)
  expect_equal(a@bounding_box@height, 1)
})

test_that("area, perimeter, and polygon match the corners", {
  for (a in list(
    ob_block_arrow(width = 3, height = 1.2, head_length = 0.8, shaft_height = 0.4),
    ob_double_arrow(width = 3, height = 1.2, head_length = 0.8, shaft_height = 0.4)
  )) {
    v <- a@vertices@xy
    shoelace <- abs(sum(
      v[, 1] * c(v[-1, 2], v[1, 2]) - c(v[-1, 1], v[1, 1]) * v[, 2]
    )) / 2
    expect_equal(a@area, shoelace)
    expect_equal(a@perimeter, sum(distance(a@segment)))
    expect_equal(a@segment@length, nrow(v))
    expect_equal(a@polygon@p[[1]]@xy, v)
  }
})

# functions ----

test_that("point_at finds the first edge from the center, and the compass points", {
  a <- ob_block_arrow(width = 3, height = 1)
  expect_equal(a@east@xy, ob_point(1.5, 0)@xy)
  expect_equal(a@west@xy, ob_point(-1.5, 0)@xy)
  # north meets the shaft, not the head
  expect_equal(a@north@xy, ob_point(0, 0.25)@xy)
  expect_equal(inside(a@point_at(c(10, 45, 170, 300)), a), c(0, 0, 0, 0))
  expect_equal(a@point_at(NA)@x, NA_real_)
  expect_equal(a@point_at(0, color = "red")@color, "red")
})

test_that("normal_at and tangent_at are perpendicular to the edge", {
  a <- ob_block_arrow(width = 3, height = 1)
  expect_equal(a@normal_at(90, distance = 2)@xy, ob_point(0, 2.25)@xy)
  # on the head's upper edge, out at 45 degrees
  p <- a@point_at(5)
  nrm <- a@normal_at(5, distance = 1)
  expect_equal(c((nrm - p)@theta) * 360, 45)
  tl <- a@tangent_at(5)
  expect_equal(distance(p, tl), 0, tolerance = 1e-10)
  expect_equal(distance(ob_point(1.5, 0), tl), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside tells points inside, on, and outside an arrow", {
  a <- ob_block_arrow(width = 3, height = 1)
  p <- ob_point(c(0, 1.1, 0, 1.4, 0), c(0, 0.3, 0.4, 0, 0.25))
  expect_equal(inside(p, a), c(1, 1, -1, 1, 0))
})

test_that("intersection with lines and circles", {
  skip_on_cran()
  a <- ob_block_arrow(width = 3, height = 1)
  i <- intersection(ob_line(slope = 0, intercept = 0.4), a)
  expect_equal(sort(i@x), c(1, 1.1))
  i <- intersection(a, ob_circle(radius = 1.2))
  expect_equal(distance(i, ob_point(0, 0)), rep(1.2, i@length), tolerance = 1e-6)
  expect_equal(i@length, 4)
})

# connect, place, and arrays ----

test_that("connect() and place() meet arrows at their edges", {
  a <- ob_block_arrow(width = 3)
  k <- connect(a, ob_block_arrow(ob_point(6, 0), width = 3))
  expect_equal(k@p1@xy, ob_point(1.5, 0)@xy)
  expect_equal(k@p2@xy, ob_point(4.5, 0)@xy)
  p <- place(ob_block_arrow(width = 3), ob_circle(), "right", sep = 1)
  expect_equal(p@west@x, 2)
})

test_that("ob_array() makes rows of arrows and takes their arguments", {
  skip_on_cran()
  a <- ob_array(ob_block_arrow(fill = "gold"), k = 3, sep = 0.5)
  expect_equal(a@length, 3)
  expect_equal(diff(a@center@x), rep(2.5, 2))
  expect_equal(a@fill, rep("gold", 3))
  a <- ob_array(ob_block_arrow(), k = 2, heads = c(1, 2), angle = 90)
  expect_equal(a@heads, c(1, 2))
  expect_equal(c(a@angle) * 360, c(90, 90))
})

# moving, turning, mirroring, and rescaling ----

test_that("rotate, reflect, rescale, and stretch keep arrows", {
  a <- ob_block_arrow(ob_point(1, 0), label = "a")
  r <- rotate(a, 90)
  expect_equal(r@center@xy, ob_point(0, 1)@xy)
  expect_equal(r@tips@xy, ob_point(0, 2)@xy)
  expect_equal(r@vertices@xy, rotate(a@vertices, 90)@xy)
  m <- ob_line(slope = 1, intercept = 0)
  rf <- reflect(ob_block_arrow(angle = 20), m)
  expect_equal((c(rf@angle) * 360) %% 360, 70)
  expect_equal(sort(rf@vertices@x), sort(reflect(ob_block_arrow(angle = 20)@vertices, m)@x))
  rs <- rescale(a, 2, origin = ob_point(1, 2))
  expect_equal(rs@center@xy, ob_point(1, -2)@xy)
  expect_equal(c(rs@width, rs@height, rs@head_length, rs@shaft_height), c(4, 2, 1, 1))
  expect_equal(rs@label@center@xy, ob_point(1, -2)@xy)
  s <- stretch(a, -2, 2)
  expect_true(S7::S7_inherits(s, ob_block_arrow))
  expect_equal(s@tips@xy, ob_point(-4, 0)@xy)
  s <- stretch(a, 2, 1)
  expect_true(S7::S7_inherits(s, ob_polygon))
})

# subsetting and binding ----

test_that("[ subsets by position and id, and bind() combines arrows", {
  a <- ob_block_arrow(
    ob_point(1:3, 0),
    heads = c(1, 2, 1),
    id = c("a", "b", "c"),
    label = c("A", "B", "C")
  )
  expect_equal(a["b"]@heads, 2)
  expect_equal(a[3]@label@label, "C")
  b <- bind(list(ob_block_arrow(id = "x"), ob_double_arrow(ob_point(3, 0), id = "y")))
  expect_true(S7::S7_inherits(b, ob_block_arrow))
  expect_equal(b@heads, c(1, 2))
  expect_equal(unbind(b)[[2]]@heads, 2)
})

# printing and drawing ----

test_that("get_tibble gives the drawn vertices of arrows with one or two heads", {
  a <- ob_block_arrow(ob_point(c(0, 5), 0), heads = c(1, 2), fill = "gold")
  d <- get_tibble(a)
  expect_equal(nrow(d), 7 + 10)
  expect_equal(
    as.matrix(d[d$group == 2, c("x", "y")]),
    a[2]@vertices@xy,
    ignore_attr = TRUE
  )
  expect_false(any(c("width", "heads", "head_length") %in% names(d)))
  expect_equal(unique(get_tibble(ob_block_arrow(vertex_radius = 0.1))$radius), 0.1)
})

test_that("arrows draw with labels, and print with their geometry", {
  skip_on_cran()
  a <- ob_block_arrow(label = "L", fill = "gold")
  expect_length(a@geom(), 2)
  b <- ggplot2::ggplot_build(ggdiagram() + a)
  expect_equal(nrow(b$data[[1]]), 7)
  x <- bind(c(ob_block_arrow(color = "red"), ob_block_arrow(x = 3)))
  expect_equal(unique(get_tibble_defaults(x)$color), c("red", "black"))
  expect_output(print(a), "shaft_height")
  expect_output(str(a), "head_length")
  expect_output(str(list(a)), "ob_block_arrow")
})
