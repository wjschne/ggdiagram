at <- function(dg, id, along) {
  dg@layout[[along]][match(id, dg@layout$id)]
}

reading <- "
pa =~ pa1 + pa2 + pa3
ld =~ ld1 + ld2 + ld3
rd =~ rd1 + rd2 + rd3
rc =~ rc1 + rc2
rd ~ pa + ld
rc ~ pa + ld + rd
pa ~~ ld
"

test_that("a small model with latent variables is laid out in two columns", {
  skip_on_cran()
  dg <- ob_path_diagram(reading)
  expect_equal(at(dg, "pa", "x"), at(dg, "ld", "x"))
  expect_equal(at(dg, "rd", "x"), at(dg, "rc", "x"))
  expect_equal(at(dg, "pa", "y"), at(dg, "rd", "y"))
  expect_equal(at(dg, "ld", "y"), at(dg, "rc", "y"))
  expect_lt(at(dg, "pa", "x"), at(dg, "rd", "x"))
  # an effect goes down to the next in its column
  expect_gt(at(dg, "rd", "y"), at(dg, "rc", "y"))
  # indicators are on the outside, centered beside their latent variable
  expect_true(all(at(dg, c("pa1", "ld3"), "x") < at(dg, "pa", "x")))
  expect_true(all(at(dg, c("rd1", "rc2"), "x") > at(dg, "rd", "x")))
  expect_equal(mean(at(dg, c("rc1", "rc2"), "y")), at(dg, "rc", "y"))
  # every effect is straight
  expect_true(all(vapply(unbind(dg@paths), \(p) S7::S7_inherits(p, ob_segment), logical(1))))
  # the covariance is on the side of the indicators
  expect_lt(mean(dg@covariances["pa ~~ ld"]@bounding_box@west@x), at(dg, "pa", "x"))
})

test_that("a diagram is in a row if a direction or `columns = FALSE` says so", {
  skip_on_cran()
  row <- ob_path_diagram(reading, columns = FALSE, residuals = "none")
  expect_equal(length(unique(at(row, c("pa", "ld", "rd", "rc"), "y"))), 1)
  up <- ob_path_diagram(reading, direction = "up", residuals = "none")
  expect_equal(up@layout, row@layout)
})

test_that("only models that columns suit have them by default", {
  columns <- function(model) {
    pt <- path_partable(model)
    path_columns_suit(pt, path_moderations(pt, TRUE))
  }
  measured <- "x =~ x1 + x2\nm =~ m1 + m2\ny =~ y1 + y2\n"
  expect_true(columns(paste0(measured, "m ~ x\ny ~ m + x")))
  expect_true(columns(paste0(measured, "y ~ m + x\nx ~~ m")))
  # no path would curve
  expect_false(columns(paste0(measured, "m ~ x\ny ~ m")))
  # no regressions, or paths both ways
  expect_false(columns(measured))
  expect_false(columns(paste0(measured, "m ~ x + y\ny ~ x + m")))
  # covariances of indicators, or of a cause with what it affects
  expect_false(columns(paste0(measured, "y ~ m + x\nx1 ~~ m1")))
  expect_false(columns(paste0(measured, "y ~ m + x\nx ~~ y")))
  # three in a column
  expect_false(columns(paste0(measured, "y ~ m + x + z")))
  # one latent variable
  expect_false(columns("y =~ y1 + y2\ny ~ x + z"))
  expect_false(columns("y ~ x + z"))
})

test_that("columns put paths that cross as few times as they can", {
  crossed <- path_columns_order(
    list(c("a", "b"), c("y", "z")),
    data.frame(from = c("a", "b"), to = c("z", "y"))
  )
  expect_equal(match("a", crossed[[1]]), match("z", crossed[[2]]))
  # between the two that affect it
  middle <- path_columns_order(
    list("x", c("m1", "m2", "y")),
    data.frame(from = c("x", "x", "m1", "m2"), to = c("m1", "m2", "y", "y"))
  )
  expect_equal(middle[[2]][2], "y")
})

test_that("larger models have columns if asked for", {
  skip_on_cran()
  model <- "
  a =~ a1 + a2\nb =~ b1 + b2\nc =~ c1 + c2\ny =~ y1 + y2
  y ~ a + b + c
  a ~~ b + c\nb ~~ c"
  row <- ob_path_diagram(model)
  expect_equal(at(row, "a", "y"), at(row, "y", "y"))
  dg <- ob_path_diagram(model, columns = TRUE)
  expect_equal(length(unique(at(dg, c("a", "b", "c"), "x"))), 1)
  # the covariance of the outer two passes the one between, but not its indicators
  over <- dg@covariances["a ~~ c"]@bounding_box@west@x
  between <- dg@covariances["a ~~ b"]@bounding_box@west@x
  expect_lt(over, between)
  expect_lt(over, dg@latent["b"]@west@x)
  expect_gt(over, dg@observed["b1"]@east@x)
})

test_that("given distances are those between columns and indicators", {
  skip_on_cran()
  dg <- ob_path_diagram(reading, layer_sep = 5, node_sep = 1, residuals = "none")
  expect_equal(dg@latent["rd"]@west@x - dg@latent["pa"]@east@x, 5)
  expect_equal(dg@latent["pa"]@west@x - dg@observed["pa1"]@east@x, 5)
  expect_equal(dg@observed["pa1"]@south@y - dg@observed["pa2"]@north@y, 1)
  dg <- ob_path_diagram(reading, layer_spacing = 7, node_spacing = 3, residuals = "none")
  expect_equal(at(dg, "rd", "x") - at(dg, "pa", "x"), 7)
  expect_equal(at(dg, "pa1", "y") - at(dg, "pa2", "y"), 3)
})

test_that("covariances of effects join the variables, not their error nodes", {
  skip_on_cran()
  model <- sub("+ rd\n", "\nrd ~~ rc\n", reading, fixed = TRUE)
  dg <- ob_path_diagram(model, residuals = "error")
  expect_equal(at(dg, "rd", "x"), at(dg, "rc", "x"))
  box <- dg@covariances["rd ~~ rc"]@bounding_box
  expect_lt(box@north@y, at(dg, "rd", "y"))
  expect_gt(box@south@y, at(dg, "rc", "y"))
})

test_that("a covariance finds its side again when a variable is moved", {
  skip_on_cran()
  model <- "a =~ a1 + a2\nb =~ b1 + b2\ny =~ y1 + y2\ny ~ a + b\na ~~ b"
  west <- \(dg) dg@covariances@bounding_box@west@x
  dg <- ob_path_diagram(model, residuals = "none")
  expect_lt(west(dg), at(dg, "a", "x") - 0.5)
  # beyond the others, the middle of the diagram is on the left
  moved <- dg |>
    place("a", from = "y", where = "right", sep = 9) |>
    place("b", from = "a", where = "below", sep = 3)
  expect_gt(moved@covariances@bounding_box@east@x, at(moved, "a", "x") + 0.5)
})

test_that("models that cannot be laid out in columns say why", {
  skip_on_cran()
  measured <- "x =~ x1 + x2\ny =~ y1 + y2\n"
  columns <- \(model, ...) ob_path_diagram(model, columns = TRUE, ...)
  expect_error(columns(measured), "latent variables and regressions")
  expect_error(columns("y ~ x"), "latent variables and regressions")
  expect_error(columns(paste0(measured, "y ~ x + w + x:w")), "moderators")
  expect_error(columns(paste0(measured, "g =~ x + y\nz ~ g")), "higher-order")
  expect_error(columns(paste0(measured, "x =~ y1\ny ~ x")), "one latent variable")
  expect_error(columns(paste0(measured, "y ~ x\nz ~ x1")), "cannot be in regressions")
  expect_error(columns(reading, direction = "up"), "causes are on the left")
  expect_error(columns(reading, waves = TRUE), "not both")
  expect_error(ob_path_diagram(reading, columns = "a"), "must be")
  two <- "level: 1\nf =~ y1 + y2 + y3\nlevel: 2\ng =~ y1 + y2 + y3"
  expect_error(columns(two), "two-level")
})
