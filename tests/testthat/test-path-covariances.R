parallel <- "m1 ~ .5*x\nm2 ~ -.4*x\ny ~ .4*m1 + -.3*m2 + .2*x\nm1 ~~ .3*m2"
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
  # the variance of the second mediator is between it and the third
  three <- "m1 ~ x\nm2 ~ x\nm3 ~ x\ny ~ m1 + m2 + m3\nm1 ~~ m2\nm2 ~~ m3\nm1 ~~ m3"
  d <- ob_path_diagram(three)
  expect_lt(right(d), 0.1)
  expect_gt(right(d, "m2 ~~ m3"), 0.9)
  expect_gt(right(d, "m1 ~~ m3"), 0.9)
  # a direction that is given is kept
  expect_gt(right(restyle(ob_path_diagram(parallel), "m1 ~~ m2", theta = 90)), 0.9)
  # variables at the ends have free sides
  d <- ob_path_diagram("y ~ x1 + x2\nx1 ~~ x2")
  expect_gt(abs(cov_ends(d, "x1 ~~ x2")$x[1] - node_at(d, "x1")[["x"]]), 0.5)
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
