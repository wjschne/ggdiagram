shares_of <- \(d, v) {
  s <- d@shares[d@shares$id == v, ]
  stats::setNames(s$share, ifelse(s$part == "source", s$source, s$part))
}

higher <- "
F1 =~ .8*x1 + .6*x2
F2 =~ .9*x3 + .7*x4
g =~ .5*F1 + .6*F2
"

test_that("show_variance() divides variance by R-squared or by origin", {
  skip_on_cran()
  d <- ob_path_diagram(higher, residuals = "none")
  expect_equal(nrow(d@shares), 0)
  r <- show_variance(d)
  expect_equal(shares_of(r, "x1"), c(explained = .64, residual = .36))
  expect_equal(shares_of(r, "F1"), c(explained = .25, residual = .75))
  expect_false("g" %in% r@shares$id)
  o <- show_variance(d, "origin")
  expect_equal(shares_of(o, "x1"), c(g = .16, F1 = .48, residual = .36))
  expect_equal(shares_of(o, "x3"), c(g = .81 * .36, F2 = .81 * .64, residual = .19))
  expect_equal(nrow(show_variance(o, "none")@shares), 0)
  expect_equal(nrow(show_variance(o, FALSE)@shares), 0)
})

test_that("shares match lavaan's R-squared, with correlated variables and residuals", {
  skip_on_cran()
  fit <- lavaan::sem(
    "
    v =~ x1 + x2 + x3
    t =~ x4 + x5 + x6
    s =~ x7 + x8 + x9
    s ~ v + t
    x7 ~~ x8
    x1 ~~ x4
    ",
    lavaan::HolzingerSwineford1939
  )
  r2 <- lavaan::lavInspect(fit, "r2")
  d <- ob_path_diagram(fit)
  for (by in c("r2", "origin")) {
    s <- show_variance(d, by)@shares
    expect_equal(unname(c(tapply(s$share, s$id, sum))), rep(1, 10))
    e <- s[s$part != "residual", ]
    expect_equal(c(tapply(e$share, e$id, sum))[names(r2)], c(r2), ignore_attr = TRUE)
  }
  # s has a share that v and t have in common, 2 * b1 * b2 * r
  p <- lavaan::standardizedSolution(fit)
  at <- \(l, o, r) p$est.std[p$lhs == l & p$op == o & p$rhs == r]
  expect_equal(
    shares_of(show_variance(d, "origin"), "s")[["shared"]],
    2 * at("s", "~", "v") * at("s", "~", "t") * at("v", "~~", "t")
  )
})

test_that("negative shares are kept in the numbers but not drawn", {
  skip_on_cran()
  d <- ob_path_diagram("y ~ .8*a + -.4*b\na ~~ .7*b")
  expect_warning(o <- show_variance(d, "origin"), "cannot be drawn")
  expect_equal(shares_of(o, "y")[["shared"]], -2 * .8 * .4 * .7)
  expect_length(path_node_layers(o, "observed"), 1)
  expect_no_warning(show_variance(d))
})

test_that("shares have the fills of their sources, before and after restyling", {
  skip_on_cran()
  d <- ob_path_diagram(higher, residuals = "none")
  o <- show_variance(d, "origin", fill = c(g = "red", F1 = "blue", F2 = "gold"))
  wedges <- \(d) path_node_layers(d, "latent")[[2]]
  bars <- \(d) path_node_layers(d, "observed")[[2]]
  expect_equal(wedges(o)@fill, c("red", "red"))
  expect_equal(bars(o)@fill, c("red", "blue", "red", "blue", "red", "gold", "red", "gold"))
  o2 <- restyle(o, "g", fill = "green")
  expect_equal(wedges(o2)@fill, c("green", "green"))
  # wedges move and grow with their nodes
  o3 <- place(restyle(o, "F1", radius = 2), "F1", from = "g", where = "left", sep = 3)
  k <- match("F1", o3@latent@id)
  expect_equal(wedges(o3)@radius[1], 2)
  expect_equal(wedges(o3)@center@x[1], o3@latent@center@x[k])
  # fills already given are kept, and the others are different
  f <- show_variance(restyle(d, "g", fill = "tan"), "origin")@latent
  expect_equal(f@fill[f@id == "g"], "tan")
  expect_equal(length(unique(f@fill)), 3)
})

test_that("bars cut any shape into parts with areas in proportion", {
  shapes <- list(
    ob_ngon(n = 5, radius = 1.3),
    ob_trapezoid(width = 3, height = 1),
    ob_ellipse(a = 2, b = 1),
    ob_rectangle(width = 2, height = 1, vertex_radius = 0.3)
  )
  for (o in shapes) {
    xy <- path_node_outline(o)
    cuts <- path_area_cuts(xy, c(0, .2, .7, 1))
    a <- vapply(1:3, \(i) {
      outline_area(cut_outline(cut_outline(xy, cuts[i], above = FALSE), cuts[i + 1], above = TRUE))
    }, numeric(1))
    expect_equal(a / outline_area(xy), c(.2, .5, .3), tolerance = 1e-4)
  }
})

test_that("show_variance() explains what it cannot use", {
  skip_on_cran()
  d <- ob_path_diagram(higher)
  expect_error(show_variance(ob_circle()), "ob_path_diagram")
  expect_error(show_variance(ob_path_diagram("f =~ a + b + c")), "standardized")
  expect_error(show_variance(d, fill = c("red", "blue")), "one color")
  expect_error(show_variance(d, "origin", fill = c(x1 = "red")), "others depend on")
  expect_error(show_variance(d, "origin", fill = c("red", "blue")), "3 variables")
  expect_error(show_variance(d, "nothing"), "must be one of")
  expect_error(show_variance(d, fill = 1), "colors")
})

test_that("check_diagram() does not take the parts of nodes for shapes", {
  skip_on_cran()
  d <- show_variance(ob_path_diagram(higher), "origin")
  found <- check_diagram(ggdiagram(font_size = 12) + d, width = 8, height = 6)
  expect_equal(nrow(found), 0)
})
