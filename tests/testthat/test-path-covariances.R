parallel <- "m1 ~ .5*x\nm2 ~ -.4*x\ny ~ .4*m1 + -.3*m2 + .2*x\nm1 ~~ .3*m2"
three <- "m1 ~ x\nm2 ~ x\nm3 ~ x\ny ~ m1 + m2 + m3\nm1 ~~ m2\nm2 ~~ m3\nm1 ~~ m3"
cov_ends <- function(d, id = "m1 ~~ m2") {
  p <- d@covariances[id]@p[[1]]
  k <- c(1, p@length)
  list(x = p@x[k], y = p@y[k])
}
node_at <- function(d, v) unlist(d@layout[d@layout$id == v, c("x", "y")])

test_that("the covariance of two mediators is between them", {
  skip_on_cran()
  d <- ob_path_diagram(parallel)
  m1 <- node_at(d, "m1")
  m2 <- node_at(d, "m2")
  e <- cov_ends(d)
  # at the middles of their facing sides
  expect_equal(e$x, rep(m1[["x"]], 2), tolerance = 0.05)
  expect_true(all(e$y < max(m1[["y"]], m2[["y"]]) - 0.9 & e$y > min(m1[["y"]], m2[["y"]]) + 0.9))
  # its label is clear of the direct path, which is straight between them
  size <- label_size_estimate(".30", path_em(d@layout))
  expect_gt(abs(d@covariances@label@center@y - node_at(d, "x")[["y"]]), size$height / 2 * 0.8)
  # and between its arrowheads
  expect_true(d@covariances@label@position >= .15 && d@covariances@label@position <= .85)
})

test_that("mediators have more room when a path passes between them", {
  skip_on_cran()
  gap <- \(m, ...) {
    d <- ob_path_diagram(m, ...)
    abs(node_at(d, "m1") - node_at(d, "m2"))
  }
  crossed <- gap(parallel)[["y"]]
  alone <- gap(sub(" + .2*x", "", parallel, fixed = TRUE))[["y"]]
  none <- gap(sub("\nm1 ~~ .3*m2", "", parallel, fixed = TRUE))[["y"]]
  expect_gt(crossed, alone)
  expect_gt(alone, none)
  # in a diagram that runs up, the room is for the width of the label
  expect_gt(gap(parallel, direction = "up")[["x"]], crossed)
  # a distance that is given is kept
  expect_equal(gap(parallel, node_spacing = 2.5)[["y"]], 2.5)
  # covariances of error nodes go around, and need no room between
  expect_equal(gap(parallel, residuals = "error")[["y"]], none, tolerance = 0.2)
})

test_that("covariances go beside mediators that have no room between them", {
  skip_on_cran()
  right <- \(d, id = "m1 ~~ m2") min(cov_ends(d, id)$x) - node_at(d, "m1")[["x"]]
  expect_gt(right(ob_path_diagram(parallel, node_spacing = 2.5)), 0.9)
  # a variance put between the second mediator and the third
  d <- restyle(ob_path_diagram(three), "m2 ~~ m2", where = "south")
  expect_lt(right(d), 0.1)
  expect_gt(right(d, "m2 ~~ m3"), 0.9)
  # a direction that is given is kept
  expect_gt(right(restyle(ob_path_diagram(parallel), "m1 ~~ m2", theta = 90)), 0.9)
  # variables at the ends have free sides
  d <- ob_path_diagram("y ~ x1 + x2\nx1 ~~ x2")
  expect_gt(abs(cov_ends(d, "x1 ~~ x2")$x[1] - node_at(d, "x1")[["x"]]), 0.5)
})

test_that("covariances of three mediators stay near them", {
  skip_on_cran()
  for (direction in c("right", "left", "up", "down")) {
    d <- ob_path_diagram(three, direction = direction)
    forward <- path_forward(direction)
    ahead <- \(x, y) x * forward[1] + y * forward[2]
    at <- \(v) do.call(ahead, as.list(unname(node_at(d, v))))
    # neighbors are joined between their facing sides
    for (id in c("m1 ~~ m2", "m2 ~~ m3")) {
      expect_true(path_cov_ends(d, d@recipes[[id]])$faces)
    }
    # the outer two are joined around the second, short of the outcome
    p <- d@covariances["m1 ~~ m3"]@p[[1]]
    reach <- max(ahead(p@x, p@y))
    expect_gt(reach, at("m2") + path_observed_half + 0.3)
    expect_lt(reach, at("y") - path_observed_half - 0.5)
    # the variance between them is at the corner toward the predictor
    turned <- d@outward[["m2"]] * pi / 180
    expect_equal(ahead(cos(turned), sin(turned)), -sqrt(0.5))
    # mediators stay midway
    expect_equal(at("m2") - at("x"), at("y") - at("m2"))
  }
})

test_that("covariances go around mediators only if there is room and no path", {
  skip_on_cran()
  around <- \(d, id = "m1 ~~ m3") path_cov_ends(d, d@recipes[[id]])$around
  d <- ob_path_diagram(three)
  expect_true(around(d))
  expect_false(around(ob_path_diagram(three, node_spacing = 2.5, residuals = "none")))
  expect_false(around(restyle(d, "m1 ~~ m3", theta = 60)))
  arc <- ob_path_diagram(three, covariance = redefault(ob_covariance, arc_bend = 0.4))
  expect_false(around(arc))
  # a path among the mediators arcs on that side
  serial <- "m1 ~ x\nm2 ~ m1\nm3 ~ m2 + m1\ny ~ m1 + m2 + m3"
  expect_identical(ob_path_diagram(serial)@outward[["m2"]] %% 90, 0)
  # layers that are given a distance keep it
  gap <- \(...) {
    d <- ob_path_diagram(three, ...)
    abs(node_at(d, "m2") - node_at(d, "x"))[["x"]]
  }
  expect_equal(gap(layer_spacing = 4), 4)
  expect_gt(gap(), 4)
  # variances with no covariance on their side stay there
  one <- "m1 ~ x\nm2 ~ x\nm3 ~ x\ny ~ m1 + m2 + m3\nm1 ~~ m2"
  expect_equal(ob_path_diagram(one)@outward[["m2"]], 270)
  # farther mediators are joined nearer the corners
  four <- "m1 ~ x\nm2 ~ x\nm3 ~ x\nm4 ~ x\ny ~ m1 + m2 + m3 + m4\nm1 ~~ m3\nm1 ~~ m4"
  d <- ob_path_diagram(four)
  expect_gt(max(cov_ends(d, "m1 ~~ m4")$x), max(cov_ends(d, "m1 ~~ m3")$x))
})

test_that("a label moved along an arc is drawn where it was moved", {
  skip_on_cran()
  d <- ob_path_diagram(
    "m1 ~ .5*x\nm2 ~ .4*x\nm3 ~ .3*x\ny ~ .4*m1 + .3*m2 + .2*m3 + .1*x\nm1 ~~ .3*m2",
    residuals = "none"
  )
  direct <- Filter(\(o) o@id == "y ~ x", part_objects(d@paths))[[1]]
  expect_true(S7::S7_inherits(direct, ob_arc))
  expect_false(is.na(direct@label@position))
  expect_equal(direct@label@hjust, direct@label@position)
})

test_that("labels stay off both heads of a line with two", {
  line <- list(cbind(c(0, 2), c(0, 0)), cbind(c(1.1, 1.1), c(-1, 1)))
  slide <- \(...) {
    slide_labels(
      line, rbind(c(.8, .6), c(0, 0)), data.frame(box_x = 0, box_y = 9, width = 1, height = 1),
      c(.5, .5), 1, rbind(c(1, 0), c(NA, NA)), head = .5, ...
    )[1]
  }
  # clear of the line that crosses, it would be on the first arrowhead
  expect_lt(slide(), .4)
  expect_gt(slide(two_headed = 1), slide())
})

test_that("a label that slid is not taken for one changed by hand", {
  skip_on_cran()
  dg <- ob_path_diagram("
    rd ~ .57*pa + .33*ld
    rc ~ .05*pa + .40*ld + .43*rd
    pa ~~ .68*ld
    rd =~ .9*r1 + .8*r2
    rc =~ .9*c1 + .8*c2
    pa =~ .9*p1 + .8*p2
    ld =~ .9*l1 + .8*l2
  ", columns = FALSE) |>
    place("rd", from = "pa", where = "right", sep = 2) |>
    place("ld", from = "pa", where = "below", sep = 2) |>
    place("rc", from = "rd", where = "below", sep = 2)
  # the labels slid along their paths, and slid again after the next move
  sloped <- Filter(\(p) isTRUE(p@label_sloped), part_objects(dg@paths))
  expect_gt(length(sloped), 0)
  for (p in sloped) {
    position <- p@label@position
    expect_equal(p@label@hjust, if (is.na(position)) 0.5 else position)
  }
  by_hand <- lapply(dg@recipes, \(r) r$by_hand$label)
  expect_true(all(lengths(by_hand) == 0))
  # one that was changed by hand is kept
  dg@paths["rc ~ rd"]@label@color <- "red"
  dg <- nudge(dg, x = 1, id = "rc")
  expect_equal(dg@paths["rc ~ rd"]@label@color, "red")
})
