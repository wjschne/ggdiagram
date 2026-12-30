p2 <- ob_point
a <- ob_circle(p2(0, 0), radius = 0.6)
b <- ob_rectangle(p2(4, 1), width = 1.6, height = 1)
e <- ob_ellipse(p2(2, 3.5), a = 1, b = 0.5)
other <- ob_circle(p2(2, 1.4), radius = 0.4)

# the least distance from each object's edge to the outline, and whether the
# object is inside it
clearance <- function(outline, ...) {
  q <- outline@p[[1]]
  bx <- c(q@x[-1], q@x[1]) - q@x
  by <- c(q@y[-1], q@y[1]) - q@y
  edges <- outline_edges(list(...))
  gap <- vapply(edges, \(o) {
    min(mapply(\(x, y) {
      t <- ((x - q@x) * bx + (y - q@y) * by) / pmax(bx^2 + by^2, 1e-20)
      t <- pmin(1, pmax(0, t))
      min(sqrt((q@x + t * bx - x)^2 + (q@y + t * by - y)^2))
    }, o$x, o$y))
  }, numeric(1))
  inside <- vapply(edges, \(o) {
    all(polyclip::pointinpolygon(o[c("x", "y")], list(x = q@x, y = q@y)) == 1)
  }, logical(1))
  list(gap = gap, inside = inside)
}

expect_encloses <- function(outline, ..., sep = 0.25) {
  expect_s7_class(outline, ob_polygon)
  expect_identical(outline@length, 1L)
  k <- clearance(outline, ...)
  expect_true(all(k$inside))
  expect_equal(k$gap, rep(sep, length(k$gap)), tolerance = 0.02)
}

test_that("outlines keep their distance from what they enclose", {
  skip_on_cran()
  expect_encloses(ob_outline(a, b, e), a, b, e)
  expect_encloses(ob_outline(a, b, e, type = "contour"), a, b, e)
  expect_encloses(ob_outline(a, b, fit_sep = 1), a, b, sep = 1)
  # at any scale
  expect_encloses(
    ob_outline(rescale(a, 100), rescale(b, 100), fit_sep = 25, type = "contour"),
    rescale(a, 100),
    rescale(b, 100),
    sep = 25
  )
  # lists, groups, and points
  expect_encloses(ob_outline(list(a, ob_group(b, e))), a, b, e)
  expect_encloses(ob_outline(p2(1:3, 0)), p2(c(1, 3), 0))
  # a contour is closer than a hull
  hull <- ob_outline(a, b, e)@p[[1]]
  contour <- ob_outline(a, b, e, type = "contour")@p[[1]]
  area <- \(p) outline_size(list(x = p@x, y = p@y))
  expect_lt(area(contour), 0.95 * area(hull))
})

test_that("outlines enclose every kind of object", {
  skip_on_cran()
  z <- ob_circle(p2(6, 3), radius = 0.5)
  kinds <- list(
    ob_ngon(n = 5), ob_star(), ob_cloud(), ob_cylinder(), ob_reuleaux(),
    ob_wedge(end = 90), ob_circular_segment(end = 120), ob_trapezoid(),
    ob_block_arrow(), ob_callout(pointer = p2(2, -2)), ob_label("abc"),
    ob_polygon(p2(c(0, 1, 0), c(0, 0, 1))), ob_segment(p2(0, 0), p2(1, 1)),
    ob_path(p2(0:2, c(0, 1, 0))), ob_bezier(p2(0:2, c(0, 1, 0))),
    ob_arc(end = 120), ob_brace(p2(0, 0), p2(2, 0)), ob_intercept(),
    ob_function(\(x) x^2, xlim = c(0, 1)), ob_rectangle(angle = 20, width = 2),
    ob_circle(p2(c(0, 3), 0)), ob_parts(c("a", "b"))
  )
  if (latex_available) {
    kinds <- c(kinds, list(ob_latex("x", width = 1, height = 1)))
  }
  for (o in kinds) {
    expect_encloses(ob_outline(o, z), o, z)
    expect_encloses(ob_outline(o, z, type = "contour"), o, z)
  }
})

test_that("outlines avoid objects", {
  skip_on_cran()
  for (type in c("hull", "contour")) {
    o <- ob_outline(a, b, e, type = type, avoid = other)
    expect_encloses(o, a, b, e)
    k <- clearance(o, other)
    expect_false(k$inside)
    expect_equal(k$gap, 0.25, tolerance = 0.02)
  }
  far <- ob_outline(a, b, avoid = p2(50, 50))
  expect_equal(far@p[[1]]@xy, ob_outline(a, b)@p[[1]]@xy)

  ring <- ob_circle(ob_polar(degree(seq(0, 330, 30)), r = 2), radius = 0.6)
  expect_warning(ob_outline(ring, avoid = ob_circle(radius = 0.3)), "surrounded")
  wall <- ob_rectangle(p2(2, 0.5), width = 0.5, height = 9)
  expect_error(ob_outline(a, b, avoid = wall), "into 2 pieces")
})

test_that("names choose parts of a diagram", {
  skip_on_cran()
  g <- ob_graph(data.frame(from = c("a", "a", "b"), to = c("b", "c", "d")))
  n <- \(i) g@nodes[i]
  expect_encloses(ob_outline(g, "b", "c"), n("b"), n("c"))
  expect_encloses(ob_outline(g, c("b", "c")), n("b"), n("c"))
  expect_encloses(ob_outline(g), n("a"), n("b"), n("c"), n("d"))
  # a diagram whose parts are named is not enclosed whole, but objects are
  expect_encloses(ob_outline(g, "b", b), n("b"), b)
  o <- ob_outline(g, "a", "d", avoid = "b", avoid_sep = 0.1)
  expect_false(clearance(o, n("b"))$inside)
  expect_error(ob_outline(g, "zz"), "no parts named")
  expect_error(ob_outline(a, "b"), "no diagram to find them in")
})

test_that("parts of path diagrams are chosen as in restyle()", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("v =~ .8*x1 + .7*x2\ns =~ .7*x3 + .6*x4\nv ~~ .4*s")
  v <- dg@latent["v"]
  x <- dg@observed
  expect_encloses(ob_outline(dg, "v", indicators_of("v")), v, x["x1"], x["x2"])
  expect_encloses(ob_outline(dg, c("v", "x1")), v, x["x1"])
  o <- ob_outline(dg, "latent", indicators_of("v"), avoid = indicators_of("s"), avoid_sep = 0.1)
  expect_identical(clearance(o, x)$inside, c(TRUE, TRUE, FALSE, FALSE))
  expect_error(ob_outline(dg, "zz"))
})

test_that("outlines are styled as polygons, and are lines by default", {
  o <- ob_outline(a)
  expect_true(is.na(o@fill))
  expect_identical(o@color, "black")
  expect_identical(ob_outline(a, color = "red")@color, "red")
  expect_identical(ob_outline(a, fill = "red")@fill, "red")
  expect_length(ob_outline(a, fill = "red")@color, 0)
  o <- ob_outline(
    a,
    style = ob_style(fill = "blue"), linewidth = 2, id = "o", label = "A"
  )
  expect_identical(o@fill, "blue")
  expect_identical(o@linewidth, 2)
  expect_identical(o@id, "o")
  expect_identical(o@label@label, "A")
})

test_that("outlines say what is wrong", {
  expect_error(ob_outline(), "at least one object")
  expect_error(ob_outline(3), "ggdiagram objects")
  expect_error(ob_outline(ob_line(slope = 1)), "no ends")
  expect_error(ob_outline(a, fit_sep = -1), "fit_sep")
  expect_error(ob_outline(a, avoid_sep = "a"), "avoid_sep")
  expect_error(ob_outline(a, type = "round"), "hull")
  expect_error(ob_outline(p2(1:2, 0), fit_sep = 0), "no area")
  expect_error(ob_outline(p2(NA_real_, 0)), "finite")
})

test_that("small objects far apart have one contour", {
  o <- ob_outline(p2(c(0, 6), c(0, 3)), type = "contour")
  expect_encloses(o, p2(c(0, 6), c(0, 3)))
})
