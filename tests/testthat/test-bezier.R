library(testthat)
library(ggdiagram)

# Helpers used across tests
bz_quad <- function(...) {
  ob_bezier(ob_point(c(0, 1, 2), c(0, 2, 0)), ...)
}
bz_lin <- function(...) {
  ob_bezier(ob_point(c(0, 2), c(0, 4)), ...)
}

# Constructor ----

test_that("constructor wraps single ob_point in list", {
  bz <- bz_lin()
  expect_equal(bz@length, 1)
  expect_true(inherits(bz@p, "list"))
})

test_that("constructor with list of ob_points", {
  bz <- ob_bezier(list(
    ob_point(c(0, 1, 2), c(0, 2, 0)),
    ob_point(c(0, 1, 2), c(1, 3, 1))
  ))
  expect_equal(bz@length, 2)
})

test_that("constructor defaults: n = 100 and label_sloped = TRUE", {
  bz <- bz_quad(n = 100)
  expect_equal(bz@n, 100)
  expect_true(bz@label_sloped)
})

test_that("constructor error when p is missing", {
  expect_error(ob_bezier(), "Must specify 2 or more control points in `p`\\.")
  expect_error(ob_bezier(list(NA, ob_point(1,1))), "Each item in list `p` must be an <ob_point> object of length 2 or more\\.")
  expect_error(ob_bezier(ob_point(1,1)), "Each item in list `p` must be an <ob_point> object of length 2 or more\\.")
})



test_that("constructor with style arguments", {
  bz <- bz_quad(color = "red", linewidth = 2)
  expect_identical(bz@color, "red")
  expect_identical(bz@linewidth, 2)
})

# Properties ----

test_that("tibble has group and p columns", {
  t <- bz_quad()@tibble
  expect_true(all(c("group", "p") %in% names(t)))
  expect_equal(nrow(t), 1)
})

test_that("tibble has one row per curve for multi-curve object", {
  bz <- ob_bezier(list(
    ob_point(c(0, 1, 2), c(0, 2, 0)),
    ob_point(c(0, 1, 2), c(1, 3, 1))
  ))
  expect_equal(nrow(bz@tibble), 2)
})

test_that("style getter and setter", {
  bz <- bz_quad(color = "red")
  expect_identical(bz@style@color, "red")
  bz@style <- ob_style(color = "blue")
  expect_identical(bz@color, "blue")
})

test_that("bounding_box is an ob_rectangle", {
  bb <- bz_quad()@bounding_box
  expect_true(S7::S7_inherits(bb, ob_rectangle))
  expect_equal(bb@southwest@x, 0)
  expect_equal(bb@southwest@y, 0)
  expect_equal(bb@northeast@x, 2)
})

test_that("path is an ob_path", {
  expect_true(S7::S7_inherits(bz_quad()@path, ob_path))
})

# midpoint ----

test_that("midpoint at position 0 returns start point", {
  mp <- bz_quad()@midpoint(0)
  expect_equal(mp@x, 0, tolerance = 1e-6)
  expect_equal(mp@y, 0, tolerance = 1e-6)
})

test_that("midpoint at position 0.5 returns curve midpoint", {
  mp <- midpoint(bz_quad())
  expect_equal(mp@x, 1, tolerance = 1e-6)
  expect_equal(mp@y, 1, tolerance = 1e-6)
})

test_that("midpoint at position 1 returns end point", {
  mp <- bz_quad()@midpoint(1)
  expect_equal(mp@x, 2, tolerance = 1e-6)
  expect_equal(mp@y, 0, tolerance = 1e-6)
})

test_that("midpoint position is a fraction of the curve's length", {
  # the arch (2t, 4t(1 - t)) is a quarter of its length long at
  # (0.3892613, 0.6269983), found by integrating its speed; t = 0.25 would
  # give (0.5, 0.75)
  mp <- bz_quad()@midpoint(0.25)
  expect_equal(c(mp@x, mp@y), c(0.3892613, 0.6269983), tolerance = 1e-5)
  # outside 0 to 1, or missing, gives NA
  expect_true(all(is.na(bz_quad()@midpoint(c(-0.1, 1.1, NA))@x)))
  # a curve with no length returns its point
  expect_equal(midpoint(ob_bezier(ob_point(c(1, 1, 1), c(2, 2, 2))))@xy, ob_point(1, 2)@xy)
})

test_that("functional @midpoint() matches midpoint() generic", {
  bz <- bz_quad()
  expect_equal(bz@midpoint()@x, midpoint(bz)@x)
  expect_equal(bz@midpoint()@y, midpoint(bz)@y)
})

# point_at_x / point_at_y ----

test_that("point_at_x returns ob_point at given x", {
  p <- bz_lin()@point_at_x(1)
  expect_true(S7::S7_inherits(p, ob_point))
  expect_equal(p@x, 1, tolerance = 0.01)
  expect_equal(p@y, 2, tolerance = 0.01)
})

test_that("point_at_x returns an empty point when x is outside the curve range", {
  p <- bz_lin()@point_at_x(-1)
  expect_true(S7::S7_inherits(p, ob_point))
  expect_length(p, 0)
})

test_that("point_at_y returns ob_point at given y", {
  p <- bz_lin()@point_at_y(2)
  expect_true(S7::S7_inherits(p, ob_point))
  expect_equal(p@x, 1, tolerance = 0.01)
  expect_equal(p@y, 2, tolerance = 0.01)
})

test_that("point_at_y returns an empty point when y is outside the curve range", {
  p <- bz_lin()@point_at_y(10)
  expect_true(S7::S7_inherits(p, ob_point))
  expect_length(p, 0)
})

test_that("point_at_x and point_at_y return every crossing in one point", {
  # an arch from (0, 0) to (2, 0) with top (1, 1), and a copy 1 unit higher
  bz <- ob_bezier(list(
    ob_point(c(0, 1, 2), c(0, 2, 0)),
    ob_point(c(0, 1, 2), c(1, 3, 1))
  ))
  # curve by curve, then value by value, in order along the curve
  p <- bz@point_at_y(c(0.5, 1.5))
  expect_true(S7::S7_inherits(p, ob_point))
  expect_equal(p@x, c(1 - sqrt(0.5), 1 + sqrt(0.5), 1 - sqrt(0.5), 1 + sqrt(0.5)))
  expect_equal(p@y, c(0.5, 0.5, 1.5, 1.5))
  # the first curve touches y = 1 at its top; the second starts and ends there
  expect_equal(bz@point_at_y(1)@xy, cbind(x = c(1, 0, 2), y = c(1, 1, 1)))
  # missing values are skipped
  expect_equal(bz@point_at_x(c(0.5, NA))@y, c(0.75, 1.75))
  expect_error(bz@point_at_x("a"), "`x` must be numeric, not a string\\.")
})

# Label ----

test_that("character label is converted to ob_label", {
  bz <- bz_quad(label = "A")
  expect_true(S7::S7_inherits(bz@label, ob_label))
  expect_identical(bz@label@label, "A")
})

test_that("ob_label passed directly is stored", {
  bz <- bz_quad(label = ob_label("B"))
  expect_identical(bz@label@label, "B")
})

test_that("1 bezier with multiple labels", {
  bz <- bz_quad(label = ob_label(letters[1:2]))
  expect_identical(bz@length, 2L)
  expect_identical(bz@label@label, letters[1:2])
})

test_that("the label's center is stored when the curve is made", {
  # at its position along the drawn curve, as for segments and arcs
  expect_equal(bz_quad(label = "A")@label@center@xy, ob_point(1, 1)@xy)
  l25 <- bz_quad(label = ob_label("A", position = 0.25))@label@center
  expect_equal(l25@xy, bz_quad()@midpoint(0.25)@xy)
  # each curve gets its own center
  two <- ob_bezier(
    list(ob_point(c(0, 1, 2), c(0, 2, 0)), ob_point(c(0, 1, 2), c(1, 3, 1))),
    label = "A"
  )
  expect_equal(two@label@center@xy, ob_point(c(1, 1), c(1, 2))@xy)
  # a center that is given is kept, and the label is drawn there
  bz <- bz_quad(label = ob_label("A", center = ob_point(5, 5)), label_sloped = FALSE)
  expect_equal(bz@label@center@xy, ob_point(5, 5)@xy)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + bz@geom())$data
  expect_equal(c(built[[2]]$x, built[[2]]$y), c(5, 5))
})

# set_label_x / set_label_y ----

test_that("set_label_x errors when curve has no label", {
  expect_error(bz_quad()@set_label_x(0.5), "does not have a label")
})

test_that("set_label_y errors when curve has no label", {
  expect_error(bz_quad()@set_label_y(0.5), "does not have a label")
})

test_that("set_label_x puts the label on the curve", {
  # the quadratic curve is (2t, 4t(1 - t)), so it peaks at (1, 1)
  q <- bz_quad(label = "X")
  expect_equal(q@set_label_x(0.5)@label@center@xy, ob_point(1, 1)@xy)
  l25 <- q@set_label_x(0.25)@label@center
  expect_equal(l25@xy, q@midpoint(0.25)@xy)
  expect_equal(l25@y, 4 * (l25@x / 2) * (1 - l25@x / 2))
  # with no values, the x of the label's own center is used, as for segments
  q25 <- bz_quad(label = ob_label("X", position = 0.25))
  expect_equal(q25@set_label_x()@label@center@x, q25@label@center@x)
  expect_equal(q25@set_label_y()@label@center@y, q25@label@center@y, tolerance = 1e-6)
})

# Subsetting ----

test_that("[ by integer extracts the correct curve", {
  bz <- ob_bezier(list(
    ob_point(c(0, 1, 2), c(0, 2, 0)),
    ob_point(c(0, 1, 2), c(1, 3, 1))
  ))
  bz2 <- bz[2]
  expect_equal(bz2@length, 1)
  expect_equal(bz2@p[[1]]@y[1], 1)
})

test_that("[ by id extracts the correct curve", {
  bz <- ob_bezier(
    list(
      ob_point(c(0, 1, 2), c(0, 2, 0)),
      ob_point(c(0, 1, 2), c(1, 3, 1))
    ),
    id = c("a", "b")
  )
  expect_equal(bz["b"]@length, 1)
  expect_equal(bz["b"]@p[[1]]@y[1], 1)
})

# geom ----

test_that("geom draws the curve", {
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + bz_quad()@geom())$data[[1]]
  expect_equal(nrow(built), 101L)
  expect_equal(range(built$x), c(0, 2))
  expect_equal(max(built$y), 1)
  # every drawn point is on the curve (2t, 4t(1 - t))
  expect_equal(built$y, 4 * (built$x / 2) * (1 - built$x / 2))
})

test_that("geom with a sloped label sets the text along the curve", {
  g <- bz_quad(label = "A", label_sloped = TRUE)@geom()
  expect_length(g, 2)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data
  expect_true("label" %in% names(built[[2]]))
  expect_equal(range(built[[2]]$x), c(0, 2))
})

test_that("geom with a non-sloped label puts it at the middle of the curve", {
  g <- bz_quad(label = "A", label_sloped = FALSE)@geom()
  expect_length(g, 2)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data
  expect_equal(c(built[[2]]$x, built[[2]]$y), c(1, 1))
})

test_that("from and to offset with direction words", {
  skip_on_cran()
  bz <- connect(ob_point(), ob_point(1,0), from_offset = "south", to_offset = "south")
  expect_equal(bz@p[[1]]@y, c(0,-1, -1, 0))
  # p setter
  bz@p <- ob_point(c(1,2,3,1), c(0,2,1,0))
  expect_length(bz@p, 1)
  bz2 <- bz
  bz2@p <- list(ob_point(c(1,2,3,1), c(0,2,1,0)))
  expect_equal(bz2@p[[1]]@y, bz@p[[1]]@y)
  # the curve's x runs from 1 to about 2.15 and its y from 0 to about 1.15,
  # so there is no point at y = 2 or at x = 0
  expect_length(bz@point_at_y(2), 0)
  expect_length(bz@point_at_x(0), 0)
  # two crossings come back in one ob_point, in order along the curve
  p2 <- bz@point_at_x(2)
  expect_equal(p2@x, c(2, 2))
  expect_equal(p2@y, c(1.150644, 0.721934), tolerance = 1e-6)
  bz2@p <- list(ob_point(c(0,2,1,0), c(1,2,3,1)))
  # a closed curve meets x = 0 at both ends, (0, 1)
  p0 <- bz2@point_at_x(0)
  expect_equal(p0@x, c(0, 0))
  expect_equal(p0@y, c(1, 1))

  bz <- connect(ob_point(), ob_point(1,0), from_offset = "south", to_offset = "south", label = "a")

  # No values: the label goes on the curve, at its middle, (0.5, -0.75)
  expect_equal(bz@set_label_x()@label@center@xy, ob_point(0.5, -0.75)@xy)
  expect_equal(bz@set_label_y()@label@center@xy, ob_point(0.5, -0.75)@xy, tolerance = 1e-3)
  # Positions
  expect_equal(bz@set_label_x(position = 0.2)@label@center@xy, bz@midpoint(0.2)@xy)
  expect_equal(bz@set_label_y(position = 0.1)@label@center@xy, bz@midpoint(0.1)@xy, tolerance = 1e-3)
  # Position outside of range
  expect_true(is.na(bz@set_label_x(position = 2)@label@center@x))
  expect_true(is.na(bz@set_label_y(position = -1)@label@center@x))

  # x and y

  expect_equal(bz@set_label_y(y = -.2)@label@center@y, -0.2, tolerance = 1e-04)
  # x and y out of range
  expect_true(is.na(bz@set_label_x(x = 2)@label@center@x))
  expect_true(is.na(bz@set_label_y(y = .2)@label@center@y))

})

# as.geom

test_that("as.geom", {
  bz <- bz_quad(label = ob_label("a"))
  expect_length(as.geom(bz), 2)

  # with position = NA and no center, the label goes at the middle, (1, 1)
  l <- ob_label("a", label.padding = ggplot2::margin(1,1,1,1))
  l@position <- NA_real_

  bz <- bz_quad(label = l,
                arrowhead_length = 2, label_sloped = FALSE)
  g <- as.geom(bz)
  expect_length(g, 2)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data
  expect_equal(c(built[[2]]$x, built[[2]]$y), c(1, 1))
})

test_that("a sloped label runs along the curve from its position", {
  hjust_of <- function(bz) {
    unique(ggplot2::ggplot_build(ggplot2::ggplot() + bz@geom())$data[[2]]$hjust)
  }
  expect_equal(hjust_of(bz_quad(label = ob_label("A", position = 0.25))), 0.25)
  l <- ob_label("A")
  l@position <- NA_real_
  expect_equal(hjust_of(bz_quad(label = l)), 0.5)
})



test_that("ob_bezier arrow properties reach the geom", {
  pts <- ob_point(c(0, 1, 2), c(0, 1, 0))
  expect_equal(ob_bezier(pts)@arrowhead_length, 7)
  expect_equal(arrow_geom_params(ob_bezier(pts))$length$head, 7)
  expect_equal(
    ob_bezier(pts, style = ob_style(arrowhead_length = 12))@arrowhead_length,
    12
  )
  bz <- ob_bezier(pts, distort = "sinewave", force_arrow = TRUE)
  expect_equal(bz@distort, "sinewave")
  expect_true(bz@force_arrow)
  expect_equal(arrow_geom_params(bz)$distort, "sinewave")
  expect_true(arrow_geom_params(bz)$force_arrow)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + bz)$data[[1]]
  expect_equal(nrow(built), 101L)
  # converting to a path keeps them
  expect_equal(bz@path@distort, "sinewave")
})

test_that("ob_covariance uses arrowhead_length", {
  cv <- ob_covariance(ob_circle(), ob_circle(x = 3))
  expect_equal(cv@arrowhead_length, 7)
  expect_equal(
    ob_covariance(ob_circle(), ob_circle(x = 3), arrowhead_length = 4)@arrowhead_length,
    4
  )
  # length_head and length_fins still work through the dots
  expect_equal(
    ob_covariance(ob_circle(), ob_circle(x = 3), length_head = 3)@length_head,
    3
  )
  expect_equal(ob_covariance(ob_point(), ob_point(3, 0))@arrowhead_length, 7)
  cv_d <- ob_covariance(ob_circle(), ob_circle(x = 3), distort = "sinewave")
  expect_equal(arrow_geom_params(cv_d)$distort, "sinewave")
})

test_that("ob_covariance(arc_bend = ) draws the arc connect() draws", {
  skip_on_cran()
  x <- ob_circle(ob_point(c(-2, 2), 0))
  a <- ob_covariance(x[1], x[2], arc_bend = 0.4)
  expect_true(S7::S7_inherits(a, ob_arc))
  # the arc of connect(), with the sign turned so that positive values bulge
  # to the same side as the default Bezier curve
  k <- connect(x[1], x[2], arc_bend = -0.4)
  expect_equal(a@center@xy, k@center@xy)
  expect_equal(a@radius, k@radius)
  expect_equal(a@start@degree, k@start@degree)
  expect_equal(a@end@degree, k@end@degree)
  expect_gt(midpoint(a)@y, 0)
  expect_gt(midpoint(ob_covariance(x[1], x[2]))@y, 0)
  expect_lt(midpoint(ob_covariance(x[1], x[2], arc_bend = -0.4))@y, 0)
  # between points, 1 makes a semicircle
  pa <- ob_covariance(ob_point(0, 0), ob_point(2, 0), arc_bend = 1)
  expect_equal(pa@center@xy, ob_point(1, 0)@xy, ignore_attr = TRUE)
  expect_equal(pa@radius, 1)
  expect_equal(midpoint(pa)@xy, ob_point(1, 1)@xy, ignore_attr = TRUE)
  # rectangles are cut at their edges, as by connect()
  r <- ob_rectangle(ob_point(c(-2, 2), 0), width = 1, height = 1)
  ra <- ob_covariance(r[1], r[2], arc_bend = 0.5)
  expect_true(S7::S7_inherits(ra, ob_arc))
  expect_equal(ra@start_point@x, -1.5, tolerance = 1e-6)
  # vectorized, with labels, styles, and the covariance defaults
  v <- ob_covariance(
    x[c(1, 1)],
    ob_circle(ob_point(c(2, 0), c(0, 3))),
    arc_bend = 0.4,
    label = c("a", "b"),
    color = "red",
    style = ob_style(color = "blue", linewidth = 2)
  )
  expect_equal(v@length, 2)
  expect_equal(v@label@label, c("a", "b"))
  expect_equal(unique(v@color), "red")
  expect_equal(unique(v@linewidth), 2)
  expect_equal(unique(v@arrowhead_length), 7)
  expect_equal(unique(v@resect), 2)
  expect_equal(v@arrow_fins, v@arrow_head)
})

test_that("ob_covariance(arc_bend = ) warns about Bezier settings", {
  skip_on_cran()
  x <- ob_circle(ob_point(c(-2, 2), 0))
  expect_warning(
    ob_covariance(x[1], x[2], arc_bend = 0.4, looseness = 2, bend = 10),
    "`bend` and `looseness` do not apply when `arc_bend` is given"
  )
  expect_warning(
    ob_covariance(x[1], x[2], arc_bend = 0.4, theta = 60),
    "`theta` does not apply when `arc_bend` is given, so it is ignored"
  )
  expect_warning(
    ob_covariance(ob_point(0, 0), ob_point(2, 0), arc_bend = 0.4, where = 90),
    "`where` does not apply"
  )
  expect_no_warning(ob_covariance(x[1], x[2], arc_bend = 0.4, theta = 45))
  expect_error(ob_covariance(x[1], x[2], arc_bend = "a"), "must be numeric")
})

test_that("path diagrams can draw covariances as arcs", {
  skip_on_cran()
  dg <- ob_path_diagram(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nvisual ~~ .3*textual",
    covariance = redefault(ob_covariance, arc_bend = 0.4)
  )
  expect_true(S7::S7_inherits(dg@covariances, ob_arc))
  dg2 <- restyle(dg, "covariances", arc_bend = 0.8)
  expect_lt(dg2@covariances@radius, dg@covariances@radius)
  # the arc is drawn with its label
  built <- ggplot2::ggplot_build(ggdiagram() + dg2)$data
  expect_true(any(vapply(built, \(d) any(d$label %in% "0.3"), logical(1))))
})

test_that("labels of arc covariances are centered on the arc, as on Beziers", {
  skip_on_cran()
  c1 <- ob_circle(ob_point(-2, 0), 0.5)
  c2 <- ob_circle(ob_point(2, 0), 0.5)
  a <- ob_covariance(c1, c2, arc_bend = 0.4, label = "A")
  b <- ob_covariance(c1, c2, label = "B")
  expect_identical(c(a@label@hjust, a@label@vjust), c(0.5, 0.5))
  expect_equal(c(a@label@center@x, a@label@center@y), c(a@midpoint()@x, a@midpoint()@y))
  # a Bezier label is centered by default (no justification set)
  expect_identical(c(b@label@hjust, b@label@vjust), numeric(0))
  # justification given by the user is kept
  a2 <- ob_covariance(c1, c2, arc_bend = 0.4, label = ob_label("A", vjust = 0))
  expect_identical(a2@label@vjust, 0)
})

test_that("an empty label is no label", {
  c1 <- ob_circle(ob_point(-2, 0), 0.5)
  c2 <- ob_circle(ob_point(2, 0), 0.5)
  expect_false(S7::S7_inherits(ob_covariance(c1, c2, label = character(0))@label, ob_label))
  expect_false(S7::S7_inherits(ob_covariance(c1@center, c2@center, label = character(0))@label, ob_label))
  # a Bezier given a label with no text draws only the curve
  bz <- ob_bezier(ob_point(c(0, 1, 2), c(0, 1, 0)), label = ob_label(character(0)))
  expect_length(as.geom(bz), 1)
  bz@label_sloped <- FALSE
  expect_length(as.geom(bz), 1)
})

test_that("ob_covariance() gives each pair its own theta, where, and looseness", {
  skip_on_cran()
  x <- ob_circle(ob_point(c(0, 0, 4), 0))
  y <- ob_circle(ob_point(c(4, 8, 8), 0))
  one_by_one <- function(...) {
    args <- list(...)
    purrr::map(seq_along(unbind(x)), \(i) {
      a <- lapply(args, \(v) if (length(v) == 1) v else v[i])
      rlang::exec(ob_covariance, x[i], y[i], !!!a)@p[[1]]@xy
    })
  }
  all_at_once <- \(...) purrr::map(ob_covariance(x, y, ...)@p, \(p) p@xy)
  expect_equal(all_at_once(theta = c(45, 55, 70)), one_by_one(theta = c(45, 55, 70)))
  expect_equal(all_at_once(looseness = c(1, 0.5, 2)), one_by_one(looseness = c(1, 0.5, 2)))
  expect_equal(all_at_once(where = c(90, 60, 30)), one_by_one(where = c(90, 60, 30)))
  expect_false(isTRUE(all.equal(
    ob_covariance(x, y, theta = c(45, 70, 45))@p[[2]]@xy,
    ob_covariance(x, y)@p[[2]]@xy
  )))
  # points too
  px <- ob_point(c(0, 0), 0)
  py <- ob_point(c(4, 8), 0)
  expect_equal(
    ob_covariance(px, py, theta = c(30, 60))@p[[2]]@xy,
    ob_covariance(px[2], py[2], theta = 60)@p[[1]]@xy
  )
  expect_error(ob_covariance(x, y, theta = c(45, 60)), "same length")
})
