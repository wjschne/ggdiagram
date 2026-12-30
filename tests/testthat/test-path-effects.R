effect_data <- function(n = 200) {
  withr::with_seed(3, {
    d <- data.frame(x = rnorm(n), w = rnorm(n))
    d$m1 <- .5 * d$x + .2 * d$w + .25 * d$x * d$w + rnorm(n)
    d$m2 <- -.4 * d$x + .4 * d$m1 + rnorm(n)
    d$y <- .4 * d$m1 - .3 * d$m2 + .15 * d$x + rnorm(n)
    d$g <- rep(c("a", "b"), n / 2)
    d
  })
}
kinds <- function(model) {
  pt <- as.data.frame(suppressWarnings(lavaan::lavaanify(model)))
  d <- path_defined_effects(model, pt, "none")
  stats::setNames(paste(d$kind, d$route), d$name)
}
serial <- "
m1 ~ a1*x
m2 ~ a2*x + d*m1
y ~ b1*m1 + b2*m2 + c*x
"

test_that("formulas are read as sums of products", {
  value <- function(e, v) {
    sum(vapply(effect_terms(e), \(t) t$k * prod(v[t$by]), numeric(1)))
  }
  v <- c(a = 1.5, b = -2, c = .3)
  formulas <- expression(
    a * b, a * b + c, a - b, -a * b, (a + 2 * b) * c, a^2 * b, (a - b)^3,
    a * b / 4, 2 * (a - a) + b, +a, a - (b - c), 0 * a, 3
  )
  for (e in formulas) {
    expect_equal(value(e, v), eval(e, as.list(v)))
  }
  for (e in expression(a / b, exp(a), a^b, a^0.5, abs(a * b), a^2 / c)) {
    expect_null(effect_terms(e))
  }
  # effects made from others
  defined <- list(ind = quote(a * b), total = quote(ind + c))
  expect_equal(length(effect_terms(quote(total), defined)), 2)
})

test_that("effects are told apart by the paths they use", {
  got <- kinds(paste(serial, "
    ind1 := b1*a1
    ind2 := a2*b2
    long := a1*d*b2
    direct := c
    all_indirect := ind1 + ind2 + long
    total := all_indirect + c
    some := ind1 + ind2
    most := ind1 + c
    difference := ind1 - ind2
    ratio := ind1/total
    broken := b1*b2
    half := .5*a1*b1
  "))
  expect_equal(unname(got), c(
    "indirect x -> m1 -> y",
    "indirect x -> m2 -> y",
    "indirect x -> m1 -> m2 -> y",
    "direct x -> y",
    "total indirect x -> y",
    "total x -> y",
    # what leaves out a route is not a total
    "other NA", "other NA", "other NA", "other NA", "other NA", "other NA"
  ))
})

test_that("effects that a moderator changes are not taken for others", {
  first <- kinds("
    m ~ a*x + w + aw*x:w
    y ~ b*m + c*x
    at0 := a*b
    high := (a + aw)*b
    index := aw*b
    total := a*b + c
  ")
  expect_equal(unname(first), c(
    "conditional x -> m -> y", "conditional x -> m -> y",
    "conditional x:w -> m -> y", "other NA"
  ))
  second <- kinds("
    m ~ a*x
    y ~ b*m + w + bw*m:w
    high := a*(b + bw)
    index := a*bw
  ")
  expect_equal(unname(second), rep("conditional x -> m -> y", 2))
})

test_that("loops, loadings, and equal labels are followed", {
  loop <- kinds("
    y1 ~ a*x + b*y2
    y2 ~ c*y1
    ind := a*c
    total := a + a*c
  ")
  expect_equal(unname(loop), c("indirect x -> y1 -> y2", "other NA"))
  loading <- kinds("
    f =~ y1 + l*y2 + y3
    f ~ a*x
    ind := a*l
  ")
  expect_equal(unname(loading), "indirect x -> f -> y2")
  equal <- kinds("
    m1 ~ a*x
    m2 ~ a*x
    y ~ b1*m1 + b2*m2
    ind := a*b2
  ")
  expect_equal(unname(equal), "indirect x -> m2 -> y")
})

test_that("effects have lavaan's estimates and intervals", {
  skip_on_cran()
  fit <- lavaan::sem(paste(serial, "ind := a1*b1\n total := a1*b1 + a2*b2 + a1*d*b2 + c"), effect_data())
  std <- lavaan::standardizedSolution(fit)
  std <- std[std$op == ":=", ]
  d <- ob_path_diagram(fit)@effects
  expect_equal(d$est, as.numeric(std$est.std))
  expect_equal(d$ci.lower, as.numeric(std$ci.lower))
  est <- lavaan::parameterEstimates(fit)
  est <- est[est$op == ":=", ]
  d <- ob_path_diagram(fit, estimates = "est")@effects
  expect_equal(d$est, as.numeric(est$est))
  expect_equal(d$ci.upper, as.numeric(est$ci.upper))
  expect_equal(d$estimates, rep("est", 2))
  # a table of estimates has intervals only for unstandardized ones
  d <- ob_path_diagram(lavaan::parameterEstimates(fit, standardized = TRUE))@effects
  expect_equal(d$est, as.numeric(std$est.std))
  expect_true(all(is.na(d$ci.lower)))
  # without standard errors there are no intervals
  none <- lavaan::sem(paste(serial, "ind := a1*b1"), effect_data(), se = "none")
  dg <- show_effects(ob_path_diagram(none))
  expect_no_match(dg@effect_labels@label[2], "[", fixed = TRUE)
})

test_that("effects in syntax with coefficients are not variables", {
  skip_on_cran()
  dg <- ob_path_diagram("
    m ~ a*x + .5*x
    y ~ b*m + .4*m + c*x + .2*x
    ind := a*b
    total := ind + c
  ") |>
    suppressWarnings()
  expect_setequal(dg@layout$id, c("x", "m", "y"))
  expect_equal(dg@data$std.all[dg@data$op == "~"], c(.5, .4, .2))
  expect_false(any(c("ind", "b") %in% dg@data$lhs))
  expect_equal(dg@effects$est, c(.2, .4))
})

test_that("show_effects() lists the effects", {
  skip_on_cran()
  fit <- lavaan::sem(paste(serial, "
    ind1 := a1*b1
    long := a1*d*b2
    difference := ind1 - long
  "), effect_data())
  dg <- ob_path_diagram(fit, labels = c(x = "Stress", m1 = "Sleep<br>quality", m2 = "Mood", y = "Work"))
  expect_null(dg@effect_labels)
  expect_output(print(dg), "defined effects: 3 (list them", fixed = TRUE)
  out <- show_effects(dg, size = 9, color = "gray30")
  rows <- strsplit(out@effect_labels@label, "<br>", fixed = TRUE)
  expect_equal(rows[[1]], c(
    "Stress \u2192 Sleep quality \u2192 Work",
    "Stress \u2192 Sleep quality \u2192 Mood \u2192 Work",
    "difference"
  ))
  expect_match(rows[[2]], "\\[\u2212?\\.\\d\\d, \u2212?\\.\\d\\d\\]$")
  expect_equal(unique(out@effect_labels@size), 9)
  # chosen, in order, and named
  out <- show_effects(dg, c("difference", "ind1"), labels = c(ind1 = "Through sleep"), ci = FALSE)
  rows <- strsplit(out@effect_labels@label, "<br>", fixed = TRUE)
  expect_equal(rows[[1]], c("difference", "Through sleep"))
  expect_no_match(rows[[2]], "[", fixed = TRUE)
  out <- show_effects(dg, "difference", labels = toupper)
  expect_equal(out@effect_labels@label[1], "DIFFERENCE")
  expect_null(show_effects(out, FALSE)@effect_labels)
})

test_that("effects that would look the same have their names", {
  skip_on_cran()
  d <- tibble::tibble(
    name = c("low", "high", "ind", "again"),
    kind = c("conditional", "conditional", "indirect", "total"),
    route = c("x -> m -> y", "x -> m -> y", "x -> m -> y", "x -> y")
  )
  dg <- ob_path_diagram("m ~ x\n y ~ m + x")
  expect_equal(path_effect_titles(dg, d), c(
    "low, x \u2192 m \u2192 y", "high, x \u2192 m \u2192 y", "ind, x \u2192 m \u2192 y",
    "Total, x \u2192 y"
  ))
  d <- d[c(3, 3), ]
  d$name[2] <- "also"
  expect_equal(path_effect_titles(dg, d), paste0(c("ind", "also"), ", x \u2192 m \u2192 y"))
})

test_that("points along a curve are those of ob_bezier", {
  p <- ob_point(c(0, 1, 3, 4), c(0, 2, -1, 1))
  xy <- bezier_curve(p, 3)
  m <- ob_bezier(p)@midpoint(c(0, 1))
  expect_equal(xy$x[c(1, 3)], m@x)
  # cubic, at its middle: (p0 + 3 p1 + 3 p2 + p3) / 8
  expect_equal(c(xy$x[2], xy$y[2]), c(16, 4) / 8)
})

test_that("the list stays clear of the diagram", {
  skip_on_cran()
  dg <- show_effects(ob_path_diagram("m ~ a*x\n y ~ b*m\n ind := a*b"))
  low <- \(d) path_drawn_extent(d, path_em(d@layout))$y
  expect_lt(dg@effect_labels@center@y[1], low(dg)[1])
  # variables moved later are followed
  moved <- place(dg, "m", from = "x", where = "below", sep = 3)
  moved <- path_place_effects(moved)
  expect_equal(moved@effect_labels@center@y[1], low(moved)[1] - 0.5)
  expect_equal(path_place_effects(moved)@effect_labels@center, moved@effect_labels@center)
  above <- show_effects(dg, where = "above", sep = 1)
  expect_equal(above@effect_labels@center@y[1], low(above)[2] + 1)
  expect_equal(above@effect_labels@vjust[1], 0)
  at <- show_effects(dg, where = ob_point(3, -7))
  expect_equal(at@effect_labels@center@y, c(-7, -7))
  # text, place, and style set with @ are kept
  hand <- dg
  hand@effect_labels@center <- ob_point(1, -9)
  hand@effect_labels@color <- "red"
  hand@effect_labels["effect names"]@label <- "Mine"
  hand <- path_place_effects(hand)
  expect_equal(hand@effect_labels@center@y, c(-9, -9))
  expect_equal(hand@effect_labels@label[1], "Mine")
  expect_equal(unique(hand@effect_labels@color), "red")
})

test_that("each group lists the effects of its paths", {
  skip_on_cran()
  model <- "
    m1 ~ c(a1, a2)*x
    y ~ c(b1, b2)*m1 + x
    ind1 := a1*b1
    ind2 := a2*b2
    difference := ind1 - ind2
  "
  fit <- lavaan::sem(model, effect_data(), group = "g")
  dg <- ob_path_diagram(fit)
  expect_equal(dg@effects$kind, c("indirect", "indirect", "other"))
  expect_equal(dg@groups$a@effects$name, c("ind1", "difference"))
  expect_equal(dg@groups$b@effects$name, c("ind2", "difference"))
  out <- show_effects(dg)
  expect_match(out@groups$b@effect_labels@label[1], "^x \u2192 m1 \u2192 y<br>difference$")
  # style set on the whole diagram goes to each group
  out@effect_labels@color <- "red"
  expect_equal(unique(out@groups$b@effect_labels@color), "red")
  expect_match(out@groups$b@effect_labels@label[1], "difference")
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + out))
  # a group with none of the effects has no list
  expect_null(show_effects(dg, "ind1")@groups$b@effect_labels)
  # in one diagram, they are told apart by name
  both <- show_effects(ob_path_diagram(fit, groups = "combined"))
  expect_match(both@effect_labels@label[1], "^ind1, x \u2192 m1 \u2192 y<br>ind2, x")
})

test_that("show_effects() explains what it cannot use", {
  skip_on_cran()
  dg <- ob_path_diagram("m ~ a*x\n y ~ b*m\n ind := a*b")
  expect_error(show_effects(ob_circle()), "ob_path_diagram")
  expect_error(show_effects(ob_path_diagram("y ~ x")), "no defined effects")
  expect_error(show_effects(dg, "indirect"), "must be among")
  expect_error(show_effects(dg, 1), "names of effects")
  expect_error(show_effects(dg, labels = "Indirect"), "names of effects")
  expect_error(show_effects(dg, labels = c(a = "Indirect")), "names of effects")
  expect_error(show_effects(dg, labels = \(x) c(x, x)), "one name")
  expect_error(show_effects(dg, ci = NA), "TRUE")
  expect_error(show_effects(dg, where = "beside"), "below")
  expect_error(show_effects(dg, where = ob_point(1:2, 1)), "one point")
  expect_error(show_effects(dg, sep = "1"), "one number")
  expect_error(show_effects(dg, colour2 = "red"), "properties of labels")
})
