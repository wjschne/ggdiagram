library(ggdiagram)
library(testthat)

lay <- function(...) ggdiagram:::path_layout(...)
at <- function(l, v) unlist(l[l$id == v, c("x", "y")])

# layout: ranks ----

test_that("a one-factor model puts the indicators below the factor", {
  l <- lay("F =~ a + b + c")
  expect_named(l, c("id", "type", "rank", "order", "x", "y"))
  expect_equal(l$id, c("a", "b", "c", "F"))
  expect_equal(l$type, c(rep("observed", 3), "latent"))
  expect_equal(l$rank, c(1L, 1L, 1L, 2L))
  expect_equal(l$order, c(1L, 2L, 3L, 1L))
  # indicators spaced 2.75 apart and centered; the factor 3.5 above them
  expect_equal(l$x, c(-2.75, 0, 2.75, 0))
  expect_equal(l$y, c(0, 0, 0, 3.5))
})

test_that("higher-order factors add layers", {
  h <- lay("g =~ F1 + F2\nF1 =~ a + b\nF2 =~ c + d")
  expect_equal(h$rank[match(c("a", "F1", "g"), h$id)], c(1L, 2L, 3L))
  # g is centered over its factors, and each factor over its indicators
  expect_equal(at(h, "g"), c(x = 0, y = 7))
  expect_equal(at(h, "F1")[["x"]], mean(c(at(h, "a")[["x"]], at(h, "b")[["x"]])))
  # without latent variables, an outcome goes one layer beyond its latest
  # predictor
  p <- lay("y ~ x1 + x2\nz ~ y\nz ~ x1")
  expect_equal(p$rank[match(c("x1", "x2", "y", "z"), p$id)], c(1L, 1L, 2L, 3L))
})

test_that("structural paths among latent variables order a row", {
  # the factors stay in one layer, predictors before outcomes, even when
  # the syntax lists the outcome first
  s <- lay("F2 =~ c + d\nF1 =~ a + b\nF2 ~ F1")
  expect_equal(s$rank[match(c("F1", "F2"), s$id)], c(2L, 2L))
  expect_equal(s$id[s$rank == 2], c("F1", "F2"))
  # and their indicators follow, so each factor is over its own
  expect_equal(s$id[s$rank == 1], c("a", "b", "c", "d"))
  expect_equal(at(s, "F2")[["x"]], mean(s$x[s$id %in% c("c", "d")]))
  # a chain: ind60 -> dem60 -> dem65, all in one row, in order
  pd <- lay("ind60 =~ x1 + x2\ndem60 =~ y1 + y2\ndem65 =~ y3 + y4\ndem60 ~ ind60\ndem65 ~ ind60 + dem60")
  row <- pd[pd$rank == 2, ]
  expect_equal(row$id, c("ind60", "dem60", "dem65"))
  expect_equal(unique(row$y), 3.5)
  # observed variables that are not indicators join the factors' layer,
  # beside their neighbors, with room for a path between them
  y <- lay("F =~ a + b\ny ~ F")
  expect_equal(y$rank[y$id == "y"], 2L)
  expect_equal(y$id[y$rank == 2], c("F", "y"))
  expect_equal(
    diff(y$x[y$rank == 2]),
    path_latent_half + path_observed_half + path_joined_sep
  )
})

# layout: order and spacing ----

test_that("indicators stay with the factor they load on most", {
  # without estimates, a cross-loading goes to the first factor in the syntax
  l <- lay("F1 =~ a + b + c\nF2 =~ c + d")
  expect_equal(l$id[l$rank == 1], c("a", "b", "c", "d"))
  expect_equal(at(l, "F1")[["x"]], mean(l$x[l$id %in% c("a", "b", "c")]))
  expect_equal(at(l, "F2")[["x"]], at(l, "d")[["x"]])
  # with estimates, to the larger standardized loading
  pt <- lavaan::lavaanify("F1 =~ a + b + c\nF2 =~ c + d")
  pt$std.all <- 0
  pt$std.all[pt$op == "=~"] <- c(0.7, 0.7, 0.2, 0.8, 0.7)
  l2 <- lay(pt)
  expect_equal(at(l2, "F2")[["x"]], mean(l2$x[l2$id %in% c("c", "d")]))
  expect_equal(at(l2, "F1")[["x"]], mean(l2$x[l2$id %in% c("a", "b")]))
  # a negative loading counts by its size
  pt$std.all[pt$op == "=~"] <- c(0.7, 0.7, 0.2, -0.8, 0.7)
  expect_equal(lay(pt)$x, l2$x)
})

test_that("variables that would overlap are spread apart around their anchors", {
  l <- lay("y1 ~ x\ny2 ~ x")
  # both outcomes want to be beside x; they are spread 2.75 apart around it
  expect_equal(abs(diff(l$y[l$rank == 2])), 2.75)
  expect_equal(mean(l$y[l$rank == 2]), at(l, "x")[["y"]])
  expect_equal(l$order[l$rank == 2], c(1L, 2L))
  # node_spacing and layer_spacing change the distances
  w <- lay("F =~ a + b", node_spacing = 3, layer_spacing = 5)
  expect_equal(w$x, c(-1.5, 1.5, 0))
  expect_equal(w$y, c(0, 0, 5))
})

# layout: direction ----

test_that("direction defaults by model type and can be set", {
  # with latent variables, the layers go up; without them, to the right
  expect_equal(at(lay("F =~ a + b"), "F")[["y"]], 3.5)
  p <- lay("y ~ x1 + x2")
  expect_equal(at(p, "y"), c(x = 3.5, y = 0))
  # the first in the syntax is on top
  expect_equal(at(p, "x1"), c(x = 0, y = 1.375))
  expect_equal(at(lay("F =~ a + b", direction = "down"), "F"), c(x = 0, y = -3.5))
  expect_equal(at(lay("F =~ a + b", direction = "left"), "F"), c(x = -3.5, y = 0))
  expect_equal(at(lay("F =~ a + b", direction = "left"), "a"), c(x = 0, y = 1.375))
  expect_equal(at(lay("y ~ x", direction = "up"), "y"), c(x = 0, y = 3.5))
  expect_error(lay("y ~ x", direction = "north"), "must be one of")
})

# layout: inputs ----

test_that("a fit, syntax, and a parameter table give the same layout", {
  m <- "F =~ a + b + c\ny ~ F"
  from_syntax <- lay(m)
  expect_equal(lay(lavaan::lavaanify(m)), from_syntax)
  # a fit uses its standardized loadings
  hs <- "Gv =~ x1 + x2 + x3 + x9\nGs =~ x7 + x8 + x9"
  fit <- lavaan::cfa(hs, data = lavaan::HolzingerSwineford1939)
  l <- lay(fit)
  std <- lavaan::standardizedSolution(fit)
  x9 <- std[std$op == "=~" & std$rhs == "x9", ]
  primary <- x9$lhs[which.max(abs(x9$est.std))]
  others <- if (primary == "Gv") c("x1", "x2", "x3") else c("x7", "x8")
  expect_equal(at(l, primary)[["x"]], mean(l$x[l$id %in% c(others, "x9")]))
  # covariance-only variables are placed in the first layer
  expect_equal(lay("y ~ x\nx ~~ w")$rank[lay("y ~ x\nx ~~ w")$id == "w"], 1L)
})

test_that("unsupported models stop with clear errors", {
  expect_error(lay(data.frame(a = 1)), "must be a lavaan fit object")
  expect_error(lay("C <~ a + b"), "composites")
  pt <- lavaan::lavaanify("F =~ a + b", ngroups = 2)
  expect_error(lay(pt), "several groups")
  expect_error(
    lay(data.frame(lhs = "d", op = ":=", rhs = "a*b")),
    "no loadings"
  )
})

# ob_path_diagram ----

hs <- lavaan::HolzingerSwineford1939
two_factor <- lavaan::cfa(
  "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
  data = hs
)

test_that("ob_path_diagram() makes the parts of a CFA diagram", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  expect_true(S7::S7_inherits(dg, ob_path_diagram))
  expect_equal(
    S7::prop_names(dg),
    c(
      "observed", "latent", "errors", "error_labels",
      "corner_labels", "effect_labels", "intercepts", "paths",
      "variances",
      "covariances", "bands", "levels", "groups", "layout", "data", "variables", "recipes", "makers",
      "outward", "direction", "error_text", "error_sep", "error_spacing",
      "error_where", "alignments", "shares", "share_fill", "corner_text",
      "residual_covariances", "effects", "effect_settings",
      "intervals", "interval_note", "interval_settings", "models", "model_note"
    )
  )
  expect_true(S7::S7_inherits(dg@observed, ob_ellipse))
  expect_true(S7::S7_inherits(dg@latent, ob_circle))
  expect_equal(dg@observed@id, paste0("x", 1:6))
  expect_equal(dg@latent@id, c("visual", "textual"))
  expect_equal(dg@observed@m1, rep(15, 6))
  expect_equal(dg@latent@radius, rep(ob_latent()@radius, 2))
  # nodes sit where the layout puts them
  lay <- dg@layout
  expect_equal(dg@latent["visual"]@center@x, lay$x[lay$id == "visual"])
  expect_equal(dg@observed["x4"]@center@y, lay$y[lay$id == "x4"])
  # 6 loadings, 8 variances, 1 covariance; no error nodes by default
  expect_equal(dg@paths@length, 6L)
  expect_equal(dg@variances@length, 8L)
  expect_equal(dg@covariances@length, 1L)
  expect_null(dg@errors)
  expect_null(dg@error_labels)
  expect_output(print(dg), "observed: 6")
})

test_that("paths, variances, and covariances are named in lavaan syntax", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, residuals = "error")
  expect_equal(dg@paths@id[1:2], c("visual =~ x1", "visual =~ x2"))
  expect_equal(dg@paths@id[7], "e_x1 -> x1")
  expect_equal(dg@variances@id, c("visual ~~ visual", "textual ~~ textual"))
  expect_equal(dg@covariances@id, "visual ~~ textual")
  expect_equal(dg@paths["textual =~ x5"]@p2@xy, dg@paths[5]@p2@xy)
  p <- ob_path_diagram("y ~ x")
  expect_equal(p@paths@id, "y ~ x")
})

test_that("paths run from edge to edge, latent to indicator", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  p1 <- dg@paths[1]
  v <- dg@latent["visual"]
  x1 <- dg@observed["x1"]
  # starts on the circle, ends on the superellipse
  expect_equal(distance(p1@p1, v@center), v@radius)
  d <- p1@p2 - x1@center
  expect_equal(abs(d@x)^15 + abs(d@y)^15, 1, tolerance = 1e-6)
})

test_that("estimates label the paths, variances, and covariances", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  std <- lavaan::standardizedSolution(two_factor)
  x1 <- std$est.std[std$op == "=~" & std$rhs == "x1"]
  expect_equal(dg@paths[1]@label@label, round_probability(x1, accuracy = 0.01))
  expect_match(dg@covariances@label@label, "^[.][0-9]{2}$")
  # fixed variances show 1.00, not 1
  # values fixed at 1 show as 1, even when lavaan gives 0.99999999999999989
  expect_equal(
    dg@variances@label@label[dg@variances@id %in% c("visual ~~ visual", "textual ~~ textual")],
    c("1", "1")
  )
  # estimates that round to 1 keep their decimals; exactly 0 shows as 0
  pt <- lavaan::lavaanify("F =~ a + b")
  pt$std.all <- 0
  pt$std.all[pt$op == "=~"] <- c(0.997, 0)
  expect_equal(ob_path_diagram(pt)@paths@label@label, c("1.00", "0"))
  # unstandardized, none, and stars
  est <- ob_path_diagram(two_factor, estimates = "est")
  # the marker loading is fixed at 1, so it shows as written
  expect_equal(est@paths[1]@label@label, "1")
  expect_match(est@paths[2]@label@label, "^[0-9]+\\.[0-9]{2}$")
  none <- ob_path_diagram(two_factor, estimates = "none")
  expect_equal(length(none@paths@label), 0)
  stars <- ob_path_diagram(two_factor, signif = TRUE)
  expect_match(stars@paths[2]@label@label, "***", fixed = TRUE)
  # syntax has no estimates, so no labels, and asking for them is an error
  expect_equal(length(ob_path_diagram("F =~ a + b")@paths@label), 0)
  expect_error(ob_path_diagram("F =~ a + b", estimates = "std.all"), "no \"std.all\" estimates")
  expect_error(ob_path_diagram(two_factor, estimates = "beta"), "must be one of")
})

test_that("residuals can be error nodes or left out", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, residuals = "error")
  # an error node for each indicator, below it, with a path to it
  expect_equal(dg@errors@id, paste0("e_x", 1:6))
  expect_true(all(dg@errors@center@y < dg@observed@center@y[1]))
  expect_equal(dg@paths@length, 12L)
  # residual variances label the error nodes; the latent variables keep
  # their variance arrows
  expect_equal(dg@error_labels@length, 6L)
  expect_equal(dg@variances@length, 2L)
  expect_true(all(dg@error_labels@center@y < dg@errors@center@y))
  none <- ob_path_diagram(two_factor, residuals = "none")
  expect_null(none@variances)
  expect_error(ob_path_diagram(two_factor, residuals = "loops"), "must be one of")
})

test_that("covariances bend away from the middle of the diagram", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  # the factors are at the top, so their covariance bows upward
  top <- max(dg@latent@center@y)
  expect_true(all(dg@covariances@p[[1]]@y >= top))
  # between indicators at the bottom, it bows downward
  low <- ob_path_diagram("F =~ a + b + c\na ~~ c")
  expect_true(all(low@covariances@p[[1]]@y <= 0))
})

test_that("labels, node makers, and path makers can be changed", {
  skip_on_cran()
  dg <- ob_path_diagram(
    two_factor,
    labels = c(x1 = "Visual Perception", visual = "*Gv*"),
    latent = redefault(ob_latent, fill = "gray90"),
    path = redefault(connect, color = "gray40")
  )
  expect_equal(dg@observed["x1"]@label@label, "Visual<br>Perception")
  expect_equal(dg@observed["x2"]@label@label, "x2")
  expect_equal(dg@latent["visual"]@label@label, "*Gv*")
  expect_equal(dg@latent@fill, rep("gray90", 2))
  expect_equal(dg@paths@color, rep("gray40", 6))
  expect_error(ob_path_diagram(two_factor, labels = "a"), "named character vector")
})

test_that("ob_path_diagram() plots without warnings, and parts can be edited", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, residuals = "error", signif = TRUE)
  expect_no_warning(b <- ggplot2::ggplot_build(ggdiagram() + dg))
  expect_gt(length(b$data), 5)
  x0 <- dg@layout$x[dg@layout$id == "visual"]
  dg@latent["visual"] <- nudge(dg@latent["visual"], x = 1)
  expect_equal(dg@latent["visual"]@center@x, x0 + 1)
  # moving a node by hand updates the layout, as place() does
  expect_equal(dg@layout$x[dg@layout$id == "visual"], x0 + 1)
  # a path model
  p <- ob_path_diagram(lavaan::sem("x4 ~ x1 + x2\nx7 ~ x4", data = hs))
  expect_null(p@latent)
  expect_equal(p@paths@length, 3L)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + p))
})

test_that("paths and covariances that pass over nodes curve around them", {
  skip_on_cran()
  m <- "ind60 =~ x1 + x2\ndem60 =~ y1 + y2\ndem65 =~ y3 + y4\ndem60 ~ ind60\ndem65 ~ ind60 + dem60"
  dg <- ob_path_diagram(m, columns = FALSE)
  # neighbors are joined by straight segments; ind60 -> dem65 arcs over dem60
  expect_true(S7::S7_inherits(dg@paths, ob_shape_list))
  ids <- vapply(unbind(dg@paths), \(o) o@id, character(1))
  arc <- unbind(dg@paths)[[which(ids == "dem65 ~ ind60")]]
  expect_true(S7::S7_inherits(arc, ob_arc))
  # it bulges forward (up), at least 4 units above the row of factors
  top <- max(arc@polygon$y)
  expect_gte(top - 3.5, 4 - 0.01)
  # a covariance between non-neighbors leaves at a wider angle and is looser
  cv <- ob_path_diagram("F1 =~ a + b\nF2 =~ c + d\nF3 =~ e + f\nF1 ~~ F3\nF1 ~~ F2")
  ends <- purrr::map(unbind(cv@covariances), \(o) o@p[[1]]@xy[1, ])
  expect_false(isTRUE(all.equal(ends[[1]], ends[[2]])))
  far <- cv@covariances[cv@covariances@id == "F1 ~~ F3"]
  near <- cv@covariances[cv@covariances@id == "F1 ~~ F2"]
  expect_gt(max(far@p[[1]]@y), max(near@p[[1]]@y))
})

test_that("the covariance maker's looseness scales covariances over other variables", {
  skip_on_cran()
  m <- "F1 =~ a + b\nF2 =~ c + d\nF3 =~ e + f\nF1 ~~ F3\nF1 ~~ F2"
  dg <- ob_path_diagram(m)
  tight <- ob_path_diagram(m, covariance = redefault(ob_covariance, looseness = 0.4))
  loose_of <- \(d) path_geometry(d, d@recipes[["F1 ~~ F3"]])$looseness
  expect_equal(loose_of(tight), loose_of(dg) / 2)
  plain <- ob_path_diagram(m, covariance = ob_covariance)
  expect_equal(loose_of(dg), loose_of(plain) * 0.8)
  top <- \(d) max(d@covariances["F1 ~~ F3"]@p[[1]]@y)
  expect_lt(top(tight), top(dg))
  # a maker without a numeric default counts as 1
  expect_equal(path_maker_looseness(function(looseness = NULL) NULL), 1)
  expect_equal(path_maker_looseness(ob_covariance), 1)
  # restyle() still sets it exactly
  r <- restyle(tight, "F1 ~~ F3", looseness = 3)
  expect_equal(path_geometry(r, r@recipes[["F1 ~~ F3"]])$looseness, 3)
})

test_that("ob_covariance() theta sets how far from the line the curve leaves", {
  a <- ob_circle()
  b <- ob_circle(ob_point(5, 0))
  expect_equal(ob_covariance(a, b, theta = 45)@p, ob_covariance(a, b)@p)
  wide <- ob_covariance(a, b, theta = 70)@p[[1]]
  # leaves at 70 degrees, so starts higher on the circle
  expect_equal(wide@xy[1, ], c(x = cos(70 * pi / 180), y = sin(70 * pi / 180)))
  pts <- ob_covariance(ob_point(0, 0), ob_point(5, 0), theta = 70)@p[[1]]
  expect_equal(atan2(pts@y[2], pts@x[2]) * 180 / pi, 70)
})

test_that("node styles do not pass to the connectors", {
  skip_on_cran()
  dg <- ob_path_diagram(
    two_factor,
    latent = redefault(ob_latent, color = NA, fill = "navy"),
    observed = redefault(ob_observed, color = NA)
  )
  # the nodes keep their style; the arrows do not take on their NA color
  # (variances and covariances leave color empty, so the geom draws black)
  expect_true(all(is.na(dg@latent@color)))
  expect_equal(unique(dg@paths@color), "black")
  expect_false(any(is.na(dg@variances@color)))
  expect_false(any(is.na(dg@covariances@color)))
  b <- ggplot2::ggplot_build(ggdiagram() + dg@variances)
  expect_false(any(is.na(b$data[[1]]$colour)))
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + dg))
})

# restyle ----

test_that("restyle() rebuilds chosen parts with new settings", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  # keywords choose kinds of parts; looser loops reach higher
  lv <- dg@variances@id %in% c("visual ~~ visual", "textual ~~ textual")
  before <- vapply(unbind(dg@variances)[lv], \(o) max(o@p[[1]]@y), numeric(1))
  dg2 <- restyle(dg, "latent variances", looseness = 2)
  after <- vapply(unbind(dg2@variances)[lv], \(o) max(o@p[[1]]@y), numeric(1))
  expect_true(all(after > before))
  # the other variances, and their order and labels, are unchanged
  expect_equal(dg2@variances@id, dg@variances@id)
  expect_equal(unbind(dg2@variances)[!lv], unbind(dg@variances)[!lv])
  expect_equal(dg2@variances@label@label, dg@variances@label@label)
  # ids choose single parts, and other parts keep changes made by hand
  dg@paths@color <- "gray40"
  dg3 <- restyle(dg, "visual =~ x2", color = "firebrick")
  expect_equal(dg3@paths@color, c("gray40", "firebrick", rep("gray40", 4)))
  # settings accumulate
  dg4 <- restyle(dg3, "visual =~ x2", linewidth = 2)
  expect_equal(dg4@paths["visual =~ x2"]@color, "firebrick")
  expect_equal(dg4@paths["visual =~ x2"]@linewidth, 2)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + dg4))
})

test_that("restyle() keywords cover each kind of part", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, residuals = "error")
  ids <- function(kw) ggdiagram:::path_restyle_ids(dg, kw)
  expect_equal(ids("loadings"), dg@paths@id[1:6])
  expect_equal(ids("error paths"), paste0("e_x", 1:6, " -> x", 1:6))
  expect_equal(ids("paths"), dg@paths@id)
  expect_equal(ids("latent variances"), c("visual ~~ visual", "textual ~~ textual"))
  expect_equal(ids("observed variances"), character(0))
  expect_equal(ids("covariances"), "visual ~~ textual")
  expect_equal(ids(c("covariances", "visual =~ x1")), c("visual ~~ textual", "visual =~ x1"))
  s <- ob_path_diagram("x4 ~ x1 + x2\nx7 ~ x4")
  expect_equal(ggdiagram:::path_restyle_ids(s, "regressions"), c("x4 ~ x1", "x4 ~ x2", "x7 ~ x4"))
  # a covariance that skips nodes keeps its computed theta unless changed
  three <- ob_path_diagram("F1 =~ a + b\nF2 =~ c + d\nF3 =~ e + f\nF1 ~~ F3")
  r <- restyle(three, "covariances", color = "red")
  expect_equal(r@recipes[["F1 ~~ F3"]]$args$theta, three@recipes[["F1 ~~ F3"]]$args$theta)
})

test_that("restyle() stops for unknown ids and bad input", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  expect_error(restyle(dg, "visual =~ x99", color = "red"), "does not have")
  expect_error(restyle(dg, "visual =~ x99", color = "red"), "latent variances")
  expect_error(restyle(list(), "paths", color = "red"), "made by `ob_path_diagram()`", fixed = TRUE)
  # a number selects by position, as in other tidyselect selections
  expect_equal(restyle(dg, 1, color = "red")@paths@color[1], "red")
  expect_error(restyle(dg, "paths", "red"), "must be named")
  # unknown settings warn, as in the functions that make the parts
  expect_warning(restyle(dg, "covariances", lineweight = 2), class = "ggdiagram_unknown_style")
})

# place ----

test_that("place() moves a variable and redraws what is attached to it", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor) |>
    place("x2", from = "visual", where = "left", sep = 2)
  v <- dg@latent["visual"]
  x2 <- dg@observed["x2"]
  # two units of space between the edges, to the left of visual
  expect_equal(x2@center@y, v@center@y)
  expect_equal(v@center@x - v@radius - (x2@center@x + 1), 2)
  expect_equal(unlist(dg@layout[dg@layout$id == "x2", c("x", "y")]), c(x = x2@center@x, y = x2@center@y))
  expect_true(is.na(dg@layout$rank[dg@layout$id == "x2"]))
  # the loading now ends on x2's right side
  p <- dg@paths["visual =~ x2"]
  expect_equal(p@p2@x, x2@center@x + 1, tolerance = 1e-6)
  # the variance points away from visual, to the left
  expect_equal(dg@outward[["x2"]], 180)
  vx <- dg@variances["x2 ~~ x2"]@p[[1]]
  expect_true(all(vx@x <= x2@center@x - 1 + 1e-3))
  # other parts are untouched
  before <- ob_path_diagram(two_factor)
  expect_equal(dg@paths["textual =~ x4"]@p1@xy, before@paths["textual =~ x4"]@p1@xy)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + dg))
})

test_that("place() keeps restyle() settings, node styles, and moves error nodes", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, residuals = "error") |>
    restyle("visual =~ x2", color = "firebrick")
  dg@observed@fill <- "gray90"
  dg <- place(dg, "x2", from = "visual", where = "left", sep = 2)
  expect_equal(dg@paths["visual =~ x2"]@color, "firebrick")
  expect_equal(dg@observed["x2"]@fill, "gray90")
  # the error node moves to x2's left, and its label with it
  e <- dg@errors["e_x2"]
  expect_lt(e@center@x, dg@observed["x2"]@center@x)
  expect_equal(e@center@y, dg@observed["x2"]@center@y)
  lb <- dg@error_labels[dg@error_labels@id == "e_x2"]
  expect_lt(lb@center@x, e@center@x)
  ep <- dg@paths["e_x2 -> x2"]
  expect_equal(ep@p2@x, dg@observed["x2"]@center@x - 1, tolerance = 1e-6)
})

test_that("place() moves a variable with a covariance out of its layer", {
  skip_on_cran()
  # a moved variable is in no layer, so its covariance cannot bulge out of
  # the side of a shared layer (before, this stopped with "missing value
  # where TRUE/FALSE needed")
  m <- suppressWarnings(lavaan::sem(
    "F =~ x1 + x2 + x3\nG =~ x4 + x5\nx1 ~~ x2\nG ~ F",
    data = hs
  ))
  dg <- ob_path_diagram(m, residuals = residual_style("error", covariances = "variables"))
  moved <- place(dg, "x1", from = "x2", where = "below", sep = 3)
  x1 <- moved@observed["x1"]
  x2 <- moved@observed["x2"]
  expect_equal(x1@center@x, x2@center@x)
  expect_equal(x2@south@y - x1@north@y, 3)
  expect_true(is.na(moved@layout$rank[moved@layout$id == "x1"]))
  # the covariance joins the two at their new places, on their left sides
  # (away from x2's error node, below it)
  p <- moved@covariances["x1 ~~ x2"]@p[[1]]
  start <- p[1]
  end <- p[p@length]
  expect_true(start@y >= x1@south@y && start@y <= x1@north@y)
  expect_true(end@y >= x2@south@y && end@y <= x2@north@y)
  expect_lt(start@x, x1@center@x)
  expect_lt(end@x, x2@center@x)
  # also beside another variable in no layer
  expect_s3_class(
    ggplot2::ggplotGrob(ggdiagram() + place(dg, "x1", from = "x3", where = "below", sep = 1)),
    "gtable"
  )
})

test_that("a covariance between neighbors with residuals on its side clears them", {
  skip_on_cran()
  # before, it joined the facing bottom corners of x1 and x2 (0.5 apart), so
  # its arrows were too short to draw and its label sat on a corner
  m <- suppressWarnings(lavaan::sem(
    "F =~ x1 + x2 + x3\nG =~ x4 + x5\nG ~ F\nx1 ~~ x2",
    data = hs
  ))
  for (res in list(residual_style("error", covariances = "variables"), "variance")) {
    dg <- ob_path_diagram(m, residuals = res)
    x1 <- dg@observed["x1"]
    x2 <- dg@observed["x2"]
    p <- dg@covariances["x1 ~~ x2"]@p[[1]]
    ends <- list(p[1], p[p@length])
    # both ends on the bottom sides, away from the corners
    for (e in ends) {
      expect_lt(abs(e@y - x1@south@y), 0.01)
    }
    xs <- sort(purrr::map_dbl(ends, \(e) e@x))
    expect_true(xs[1] > x1@west@x + 0.1 && xs[1] < x1@east@x - 0.1)
    expect_true(xs[2] > x2@west@x + 0.1 && xs[2] < x2@east@x - 0.1)
    # and it dips below them
    expect_lt(min(p@y), x1@south@y - 0.3)
    expect_no_warning(
      ggplot2::ggplotGrob(ggdiagram() + dg@covariances["x1 ~~ x2"])
    )
  }
})

test_that("covariances beside variances are shallow, with separate ends", {
  skip_on_cran()
  model <- "F =~ .7*x1 + .7*x2 + .7*x3 + .7*x4\nx1 ~~ .2*x2 + .1*x3\nx2 ~~ .2*x3"
  for (node in list(ob_observed, redefault(ob_rectangle, width = 2.4, height = 1))) {
    dg <- ob_path_diagram(model, observed = node)
    curve <- \(d, id) d@covariances[id]@p[[1]]
    bottom <- dg@observed["x1"]@south@y
    near <- curve(dg, "x1 ~~ x2")
    span <- abs(near@x[4] - near@x[1])
    # (a cubic reaches 3/4 of the way to its control points)
    expect_lte(0.75 * (bottom - min(near@y)), span)
    expect_equal(near@y[c(1, 4)], rep(bottom, 2), tolerance = 0.01)
    # from the middle of x1's side: the variance, the farther covariance, the
    # nearer one, and the corner
    v1 <- dg@variances["x1 ~~ x1"]@p[[1]]
    at <- c(max(v1@x[c(1, 5)]), min(curve(dg, "x1 ~~ x3")@x), min(near@x), dg@observed["x1"]@east@x)
    expect_true(all(diff(at) > 0))
    # the curve over x2 is below its variance
    v2 <- dg@variances["x2 ~~ x2"]@p[[1]]
    expect_lt(min(curve(dg, "x1 ~~ x3")@y), min(v2@y) - 1)
  }
  # the maker's looseness still counts, and restyle() wins
  dg <- ob_path_diagram(model)
  low <- \(d) min(d@covariances["x1 ~~ x2"]@p[[1]]@y)
  loose <- ob_path_diagram(model, covariance = redefault(ob_covariance, looseness = 2))
  expect_lt(low(loose), low(dg))
  mine <- restyle(dg, "x1 ~~ x2", theta = 55)
  expect_lt(low(mine), low(dg) - 1)
})

test_that("loadings that share an indicator are spread around its middle", {
  skip_on_cran()
  model <- "A =~ .4*a1 + .4*a2 + .4*a3 + .4*b1\nB =~ .4*b1 + .4*b2 + .4*b3 + .4*a3\nA ~~ .3*B"
  dg <- ob_path_diagram(model)
  end <- \(d, id) c(d@paths[id]@p2@x, d@paths[id]@p2@y)
  for (v in c("a3", "b1")) {
    top <- dg@observed[v]@north
    a <- end(dg, paste("A =~", v))
    b <- end(dg, paste("B =~", v))
    # on the top, in the order of A and B, as far from its middle as each other
    expect_equal(c(a[2], b[2]), rep(top@y, 2), tolerance = 0.01)
    expect_lt(a[1], b[1])
    expect_equal((a[1] + b[1]) / 2, top@x)
    expect_lt(b[1] - a[1], 1)
  }
  # an indicator of one latent variable: from its center, as before
  alone <- dg@paths["A =~ a1"]
  a1 <- dg@observed["a1"]@center
  off <- \(p) (p@x - a1@x) * (alone@p1@y - a1@y) - (p@y - a1@y) * (alone@p1@x - a1@x)
  expect_equal(off(alone@p2), 0, tolerance = 0.001)
  # B moved to the left of A: the ends trade places
  moved <- place(dg, "B", from = "A", where = "left", sep = 1)
  expect_gt(end(moved, "A =~ a3")[1], end(moved, "B =~ a3")[1])
  # one of them omitted: the other points at the center again
  one <- omit(dg, "B =~ a3")
  p <- one@paths["A =~ a3"]
  a3 <- one@observed["a3"]@center
  off <- (p@p2@x - a3@x) * (p@p1@y - a3@y) - (p@p2@y - a3@y) * (p@p1@x - a3@x)
  expect_equal(off, 0, tolerance = 0.001)
  # all the indicators of a general factor are shared: from the center
  growth <- ob_path_diagram("i =~ 1*t1 + 1*t2 + 1*t3\ns =~ 0*t1 + 1*t2 + 2*t3")
  expect_null(path_loading_end(growth, growth@recipes[["i =~ t1"]]))
  # an end that was set stays
  set <- restyle(dg, "A =~ a3", to = "west")
  expect_equal(end(set, "A =~ a3"), c(dg@observed["a3"]@west@x, dg@observed["a3"]@west@y))
})

test_that("a wide row of indicators is further from its latent variable", {
  skip_on_cran()
  model <- \(n) paste("F =~", paste0("x", seq_len(n), collapse = " + "))
  gap <- \(d) abs(d@latent@center@y[1] - d@observed@center@y[1])
  usual <- gap(ob_path_diagram(model(3)))
  expect_equal(gap(ob_path_diagram(model(5))), usual)
  # as far as the outermost loading reaches along the row, up to a limit
  expect_equal(gap(ob_path_diagram(model(7))), 7.2)
  expect_equal(gap(ob_path_diagram(model(12))), path_most_layer_gap)
  # a distance that is given is kept
  expect_equal(gap(ob_path_diagram(model(7), layer_spacing = 5)), 5)
  expect_equal(gap(ob_path_diagram(model(7), layer_sep = 2.55)), usual)
  # side by side, the distance is horizontal
  side <- ob_path_diagram(model(7), direction = "right")
  expect_equal(abs(side@latent@center@x - side@observed@center@x[1]), 7.2)
  # wide boxes have a longer side to meet, and need less
  wide <- ob_path_diagram(model(7), observed = redefault(ob_rectangle, width = 4, height = 2))
  expect_equal(gap(wide), 3 * 4.4 / 2)
  # only the layers with a wide row are moved apart
  dg <- ob_path_diagram(paste0(model(7), "\nA =~ a1 + a2 + a3\nG =~ F + A"))
  y <- dg@latent@center@y
  expect_equal(sort(unique(round(diff(sort(unique(c(0, y)))), 6))), round(c(2 * path_latent_half + diagram_option("layer_sep"), 7.2), 6))
  # a loading that is aimed at the middle of the side does not count, however
  # far it reaches
  far <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nC =~ c1 + c2 + c3 + a1"
  expect_equal(gap(ob_path_diagram(far)), usual)
  # those of a general factor do
  bifactor <- "G =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8\nS =~ x1 + x2 + x3 + x4\nT =~ x5 + x6 + x7 + x8"
  expect_equal(gap(ob_path_diagram(bifactor)), path_most_layer_gap)
})

test_that("variances leave room where covariances crowd a side", {
  skip_on_cran()
  model <- "F =~ .7*x1 + .7*x2 + .7*x3 + .7*x4\nx1 ~~ .2*x2"
  share <- \(d) path_variance_width(d) / (2 * d@observed["x1"]@a)
  dg <- ob_path_diagram(model)
  expect_equal(share(dg), 0.5)
  two <- ob_path_diagram(paste0(model, " + .1*x3"))
  three <- ob_path_diagram(paste0(model, " + .1*x3 + .1*x4"))
  expect_lt(share(two), 0.5)
  expect_lt(share(three), share(two))
  expect_gte(share(three), 0.4)
  # a covariance on each side of x2 is not crowded
  expect_equal(share(ob_path_diagram(paste0(model, "\nx2 ~~ .2*x3"))), 0.5)
  # with the covariances omitted, the variances are drawn wider
  wide <- omit(three, "covariances")
  ends <- \(d) range(d@variances["x4 ~~ x4"]@p[[1]]@x[c(1, 5)])
  expect_equal(diff(ends(wide)), path_variance_width(dg), tolerance = 1e-5)
})

test_that("variances have one size however residuals are drawn", {
  skip_on_cran()
  model <- "F =~ .7*x1 + .7*x2 + .7*x3\nG =~ .7*x4 + .7*x5 + .7*x6\nF ~~ .3*G"
  w <- path_variance_width(ob_path_diagram(model))
  for (style in c("error", "arrow", "ram", "lisrel")) {
    expect_equal(path_variance_width(ob_path_diagram(model, residuals = residual_style(style))), w)
  }
  # from the side of a wide box that its own variance is on
  wide <- ob_path_diagram(model, observed = redefault(ob_rectangle, width = 3.2, height = 1))
  own <- restyle(wide, "observed variances", theta = 60)
  expect_equal(path_variance_width(own), path_variance_width(wide))
})

test_that("covariances follow the width of the variances", {
  skip_on_cran()
  model <- "F =~ .7*x1 + .7*x2 + .7*x3 + .7*x4\nx1 ~~ .2*x2\nx3 ~~ .2*x4"
  dg <- ob_path_diagram(model)
  # smaller x1 and x2 make every variance smaller
  small <- restyle(dg, c("x1", "x2", "x3"), a = 0.5, b = 0.5)
  drawn <- path_rebuild(small, "x3 ~~ x4")
  expect_equal(small@covariances["x3 ~~ x4"]@p, drawn@covariances["x3 ~~ x4"]@p)
  expect_false(isTRUE(all.equal(
    small@recipes[["x3 ~~ x4"]]$width,
    dg@recipes[["x3 ~~ x4"]]$width
  )))
})

test_that("place() takes a shape as from, and stops for bad input", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  moved <- place(dg, "x1", from = ob_point(-10, 0), where = "left", sep = 1)
  expect_equal(moved@observed["x1"]@center@x, -12)
  # with where left out, the default direction (right) is used
  right <- place(dg, "x1", from = "visual")
  expect_gt(right@observed["x1"]@center@x, dg@latent["visual"]@center@x)
  expect_equal(right@observed["x1"]@center@y, dg@latent["visual"]@center@y)
  # the name can come before or after a named where, with sep left out
  a <- place(dg, "x1", from = "visual", where = "left")
  b <- place(dg, "x1", where = "left", from = "visual")
  expect_equal(a@observed["x1"]@center@xy, b@observed["x1"]@center@xy)
  expect_lt(a@observed["x1"]@center@x, dg@latent["visual"]@center@x)
  expect_error(place(dg, "x99", from = "visual", where = "left"), "names of variables")
  expect_error(place(dg, "x99", from = "visual"), "not \"x99\"")
  expect_error(place(dg, "x1", from = "nope"), "must be the name of a variable")
  expect_error(place(dg, from = "visual"), "names of the variables to move")
})

# align_labels ----

# the point on a path's line, between its ends, closest to its label
on_segment <- function(o) {
  p1 <- o@p1@xy[1, ]
  p2 <- o@p2@xy[1, ]
  lc <- o@label@center@xy[1, ]
  t <- sum((lc - p1) * (p2 - p1)) / sum((p2 - p1)^2)
  c(t = t, d = sqrt(sum((p1 + t * (p2 - p1) - lc)^2)))
}

test_that("align_labels() lines up loading labels on their paths", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, align_loadings = FALSE)
  # labels at the middle of each path start at different heights
  expect_gt(length(unique(round(dg@paths@label@center@y, 6))), 1)
  al <- align_labels(dg, "loadings")
  y <- al@paths@label@center@y
  expect_equal(y, rep(y[1], 6))
  # at the average middle of the paths
  mids <- vapply(unbind(dg@paths), \(o) o@midpoint(0.5)@y, numeric(1))
  expect_equal(y[1], mean(mids))
  # each label is still on its own path, between its ends
  for (o in unbind(al@paths)) {
    s <- on_segment(o)
    expect_equal(s[["d"]], 0, tolerance = 1e-8)
    expect_true(s[["t"]] >= 0 && s[["t"]] <= 1)
  }
  # position moves them toward the ends (paths run down from the factors)
  near <- align_labels(dg, "loadings", position = 0.8)
  expect_lt(near@paths@label@center@y[1], y[1])
  # value sets the coordinate
  at <- align_labels(dg, value = 2)
  expect_equal(at@paths@label@center@y, rep(2, 6))
  # other parts, and the labels' text, are unchanged
  expect_equal(al@variances, dg@variances)
  expect_equal(al@paths@label@label, dg@paths@label@label)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + al))
})

test_that("align_labels() chooses paths by id and works sideways", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, align_loadings = FALSE)
  one <- align_labels(dg, c("visual =~ x1", "visual =~ x2"), value = 2)
  expect_equal(one@paths@label@center@y[1:2], c(2, 2))
  expect_equal(one@paths@label@center[3:6], dg@paths@label@center[3:6])
  # layers side by side share x
  side <- align_labels(ob_path_diagram(two_factor, direction = "right", align_loadings = FALSE))
  x <- side@paths@label@center@x
  expect_equal(x, rep(x[1], 6))
})

test_that("align_labels() stacks crossing labels of different factors", {
  skip_on_cran()
  m <- "i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4\ns =~ 0*t1 + 1*t2 + 2*t3 + 3*t4"
  # (with the distances given, growth factors are not spaced like the waves)
  dg <- ob_path_diagram(m, node_sep = 0.4)
  ids <- dg@paths@id
  y <- dg@paths@label@center@y
  yi <- unique(round(y[startsWith(ids, "i =~")], 6))
  ys <- unique(round(y[startsWith(ids, "s =~")], 6))
  # each factor's labels at one height of their own, i's nearer the factors
  expect_length(yi, 1)
  expect_length(ys, 1)
  expect_gt(yi - ys, 1.45 * diagram_label_em)
  # centered on where they would all have been
  mids <- vapply(unbind(dg@paths), \(o) o@midpoint(0.5)@y, numeric(1))
  expect_equal((yi + ys) / 2, mean(mids), tolerance = 1e-6)
  for (o in unbind(dg@paths)) {
    expect_equal(on_segment(o)[["d"]], 0, tolerance = 1e-8)
  }
  # side by side, they are stacked in x, i's nearer the factors
  side <- ob_path_diagram(m, direction = "right", node_sep = 0.4)
  x <- side@paths@label@center@x
  xi <- unique(round(x[startsWith(ids, "i =~")], 6))
  xs <- unique(round(x[startsWith(ids, "s =~")], 6))
  expect_length(xi, 1)
  expect_length(xs, 1)
  expect_gt(xi, xs)
  # factors whose labels do not crowd share one height
  two <- ob_path_diagram(two_factor)
  expect_length(unique(round(two@paths@label@center@y, 6)), 1)
})

test_that("align_labels() groups paths by the layers they join", {
  skip_on_cran()
  m <- "ind60 =~ x1 + x2 + x3\ndem60 =~ y1 + y2 + y3 + y4\ndem65 =~ y5 + y6 + y7 + y8\ndem60 ~ ind60\ndem65 ~ ind60 + dem60"
  fit <- lavaan::sem(m, data = lavaan::PoliticalDemocracy)
  before <- ob_path_diagram(fit, align_loadings = FALSE, columns = FALSE)
  dg <- align_labels(before)
  pp <- ggdiagram:::part_objects(dg@paths)
  ids <- vapply(pp, \(o) o@id, character(1))
  y <- vapply(pp, \(o) o@label@center@y, numeric(1))
  ld <- grepl("=~", ids)
  expect_equal(y[ld], rep(y[ld][1], sum(ld)))
  # regressions within the row of factors cross the axis and keep their
  # labels, the arc over dem60 included, without a warning
  y0 <- vapply(
    ggdiagram:::part_objects(before@paths),
    \(o) o@label@center@y,
    numeric(1)
  )
  expect_equal(y[!ld], y0[!ld])
  # a path model runs right: paths between layers 1 and 2, 2 and 3, and 1
  # and 3 are aligned apart, on x
  p <- ob_path_diagram(lavaan::sem("x4 ~ x1 + x2\nx7 ~ x4 + x1", data = hs), align_loadings = FALSE)
  al <- align_labels(p, position = 0.3)
  # x7 ~ x1 arcs around x4, so the paths are a list of segments and an arc
  objs <- ggdiagram:::part_objects(al@paths)
  x <- stats::setNames(
    vapply(objs, \(o) o@label@center@x, numeric(1)),
    vapply(objs, \(o) o@id, character(1))
  )
  expect_equal(x[["x4 ~ x1"]], x[["x4 ~ x2"]])
  p_objs <- ggdiagram:::part_objects(p@paths)
  mids <- vapply(p_objs, \(o) o@midpoint(0.3)@x, numeric(1))
  names(mids) <- vapply(p_objs, \(o) o@id, character(1))
  expect_equal(x[["x4 ~ x1"]], mean(mids[c("x4 ~ x1", "x4 ~ x2")]))
  expect_equal(x[["x7 ~ x4"]], mids[["x7 ~ x4"]])
  expect_equal(x[["x7 ~ x1"]], mids[["x7 ~ x1"]])
})

test_that("align_labels() keeps labels on curved paths", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, align_loadings = FALSE) |>
    restyle("visual =~ x1", arc_bend = 0.3)
  al <- align_labels(dg, "loadings")
  pp <- ggdiagram:::part_objects(al@paths)
  y <- vapply(pp, \(o) o@label@center@y, numeric(1))
  expect_equal(y, rep(y[2], 6))
  arc <- pp[[1]]
  expect_true(S7::S7_inherits(arc, ob_arc))
  # the label is on the arc: its distance from the center is the radius
  expect_equal(
    sqrt(sum((arc@label@center@xy[1, ] - arc@center@xy[1, ])^2)),
    arc@radius
  )
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + al))
})

test_that("align_labels() lasts through restyle() and place()", {
  skip_on_cran()
  dg <- align_labels(ob_path_diagram(two_factor, align_loadings = FALSE), "loadings")
  y0 <- dg@paths@label@center@y[1]
  rs <- restyle(dg, "visual =~ x2", color = "firebrick", label = "new")
  expect_equal(rs@paths@label@center@y, rep(y0, 6))
  expect_equal(rs@paths["visual =~ x2"]@label@label, "new")
  # a node moved within its layer is still aligned with it
  pl <- place(dg, "x3", from = "x2", where = "right", sep = 0.25)
  y <- pl@paths@label@center@y
  expect_equal(y, rep(y[1], 6))
  # aligning again replaces the earlier alignment
  again <- align_labels(dg, "visual =~ x1", value = 2)
  expect_length(again@alignments, 2)
  expect_equal(again@alignments[[1]]$ids, dg@paths@id[2:6])
  rs2 <- restyle(again, "loadings", color = "gray40")
  expect_equal(rs2@paths@label@center@y, c(2, rep(again@paths@label@center@y[2], 5)))
})

test_that("align_labels() warns for paths that miss, and stops for bad input", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, align_loadings = FALSE)
  expect_warning(
    out <- align_labels(dg, "visual =~ x1", value = 100),
    "This path does not reach `y = 100`, so its label stays"
  )
  expect_equal(out@paths@label@center, dg@paths@label@center)
  # redrawn later (or aligning other paths), the label goes quietly to the
  # alignment's position along its path
  expect_no_warning(rs <- restyle(out, "visual =~ x1", color = "red"))
  p <- rs@paths["visual =~ x1"]
  expect_equal(p@label@center@xy, p@midpoint(0.5)@xy)
  expect_no_warning(align_labels(out, "visual =~ x2", position = 0.4))
  expect_error(align_labels(dg@paths), "made by")
  expect_error(align_labels(dg, "visual ~~ textual"), "must choose paths")
  expect_error(align_labels(dg, "nope"), "does not have")
  expect_error(align_labels(dg, position = 2), "from 0 to 1")
  expect_error(align_labels(dg, value = "a"), "single number")
})

test_that("moving factors does not warn about aligned loadings", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  # as in fig-place in lavaan-diagrams.qmd: the factors move around a point
  # while their indicators are still in a row, so some aligned loadings are
  # too short to reach their shared height until the indicators move too
  expect_no_warning(
    dg <- ob_path_diagram(fit, residuals = "none") |>
      place("latent", from = ob_point(), where = c(90, 210, 330), sep = 3)
  )
  expect_no_warning(
    arrange_indicators(dg, "latent", where = c(90, 210, 330), layer_sep = 3.5)
  )
})

test_that("restyle() takes tidyselect selections of the ids", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  sel <- function(...) ggdiagram:::path_select(dg, rlang::quo(...))
  expect_equal(sel(starts_with("textual =~")), paste0("textual =~ x", 4:6))
  expect_equal(sel(ends_with("~~ x1")), "x1 ~~ x1")
  expect_equal(
    sel(contains("=~") & !starts_with("visual")),
    paste0("textual =~ x", 4:6)
  )
  expect_equal(sel(`visual =~ x1`), "visual =~ x1")
  expect_equal(sel(all_of(c("visual =~ x2", "x2 ~~ x2"))), c("visual =~ x2", "x2 ~~ x2"))
  expect_equal(sel(-c(starts_with("visual"), contains("~~"))), paste0("textual =~ x", 4:6))
  # strings, written out or in a variable, can still hold keywords
  expect_equal(sel("latent variances"), c("visual ~~ visual", "textual ~~ textual"))
  my_ids <- c("visual =~ x1", "covariances")
  expect_equal(sel(my_ids), c("visual =~ x1", "visual ~~ textual"))
  # used in restyle()
  r <- restyle(dg, starts_with("textual =~"), color = "firebrick")
  expect_equal(r@paths@color, rep(c("black", "firebrick"), each = 3))
  # errors
  expect_error(restyle(dg, nope, color = "red"), "could not choose parts")
  expect_error(restyle(dg, starts_with("zzz"), color = "red"), "chose no parts")
  expect_error(restyle(dg, color = "red"), "must choose the parts")
})

test_that("align_labels() takes tidyselect selections, as restyle() does", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor, align_loadings = FALSE)
  # the same paths, chosen three ways
  by_id <- align_labels(dg, c("visual =~ x1", "visual =~ x2", "visual =~ x3"), value = 2)
  by_helper <- align_labels(dg, starts_with("visual =~"), value = 2)
  expect_equal(by_helper@paths@label@center@xy, by_id@paths@label@center@xy)
  expect_equal(by_helper@alignments[[1]]$ids, paste0("visual =~ x", 1:3))
  # the default still chooses every path
  expect_equal(align_labels(dg)@alignments[[1]]$ids, dg@paths@id)
  # the chosen ids are kept, so a later restyle() realigns the same paths
  r <- restyle(by_helper, "visual =~ x1", color = "red")
  expect_equal(r@paths@label@center@xy, by_helper@paths@label@center@xy)
  # selections must choose paths only, and must choose something
  expect_error(align_labels(dg, ends_with("~~ x1")), "must choose paths")
  expect_error(align_labels(dg, starts_with("zzz")), "chose no parts")
})

# ob_path_diagram ----

test_that("parts of a diagram can be read and changed with @", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  dg@paths@color <- "gray40"
  expect_equal(unique(dg@paths@color), "gray40")
  dg@latent["visual"]@fill <- "firebrick"
  expect_equal(dg@latent["visual"]@fill, "firebrick")
  # one connector, by id
  dg@paths["visual =~ x2"]@linetype <- "dashed"
  expect_equal(dg@paths["visual =~ x2"]@linetype, "dashed")
  expect_equal(dg@paths@id, ob_path_diagram(two_factor)@paths@id)
  dg@variances["visual ~~ visual"]@color <- "blue"
  expect_equal(dg@variances["visual ~~ visual"]@color, "blue")
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + dg))
})

test_that("moving a node with @ redraws what is attached to it", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  dg@observed["x1"]@center <- ob_point(-8, 3)
  expect_equal(unlist(dg@layout[dg@layout$id == "x1", c("x", "y")]), c(x = -8, y = 3))
  expect_equal(dg@outward[["x1"]], 180)
  # the loading now ends on x1, and its variance faces away from visual
  end <- dg@paths["visual =~ x1"]@p2
  expect_equal(abs(end@x + 8)^15 + abs(end@y - 3)^15, 1, tolerance = 1e-6)
  expect_true(all(dg@variances["x1 ~~ x1"]@p[[1]]@x <= -9 + 1e-3))
  # the same as place()
  pl <- place(ob_path_diagram(two_factor), "x1", from = ob_point(-8, 3), where = 0, sep = 0)
  expect_equal(pl@layout$x[pl@layout$id == "x1"], -7)
})

test_that("a diagram describes its variables and prints briefly", {
  skip_on_cran()
  dg <- ob_path_diagram("F =~ a + b\ny ~ F\nz ~ y")
  expect_equal(dg@variables$id, dg@layout$id)
  expect_equal(
    dg@variables$role[match(c("a", "F", "y", "z"), dg@variables$id)],
    c("indicator", "factor", "outcome", "outcome")
  )
  expect_output(str(dg), "@ paths")
  expect_output(print(dg), "<ob_path_diagram>")
})

test_that("[<- replaces connectors by id and keeps their labels", {
  s <- ob_segment(
    ob_point(0, 0:2),
    ob_point(1, 0:2),
    label = c("a", "b", "c"),
    label_sloped = FALSE,
    id = c("p", "q", "r")
  )
  s["q"] <- ob_segment(ob_point(0, 5), ob_point(1, 5), label = "new", id = "q")
  expect_equal(s@p1@y, c(0, 5, 2))
  expect_equal(s@label@label, c("a", "new", "c"))
  expect_equal(s@id, c("p", "q", "r"))
  expect_error(s["q"] <- ob_point(0, 0), "must be a <ob_segment>")
})

test_that("objects where only some have a named linetype draw the rest solid", {
  s <- ob_segment(ob_point(0, 0:1), ob_point(1, 0:1), linetype = c(NA, "dashed"))
  b <- ggplot2::ggplot_build(ggdiagram() + s)
  d <- b$data[[1]]
  expect_equal(unique(d$linetype[d$y == 0]), "solid")
  expect_equal(unique(d$linetype[d$y == 1]), "dashed")
})

# model syntax ----

test_that("syntax without coefficients draws paths without labels", {
  skip_on_cran()
  dg <- ob_path_diagram("F =~ a + b + c")
  expect_equal(dg@paths@length, 3L)
  expect_length(dg@paths@label, 0)
  expect_length(dg@variances@label, 0)
})

test_that("syntax with standardized coefficients is completed with simstandard", {
  skip_on_cran()
  skip_if_not_installed("simstandard")
  m <- "
  visual  =~ .7*x1 + .8*x2 + .6*x3
  textual =~ .8*x4 + .7*x5 + .75*x6
  visual ~~ .4*textual
  "
  dg <- ob_path_diagram(m)
  expect_equal(dg@paths@label@label, c(".70", ".80", ".60", ".80", ".70", ".75"))
  expect_equal(dg@covariances@label@label, ".40")
  # model_complete() adds the residual variances (1 - loading^2) and fixes
  # the latent variances at 1
  v <- dg@variances
  expect_equal(v@label@label[v@id == "x1 ~~ x1"], ".51")
  expect_equal(v@label@label[v@id == "visual ~~ visual"], "1")
  expect_equal(dg@data$std.all, dg@data$ustart)
  # the same as the completed syntax given directly, which is not
  # completed again
  completed <- simstandard::model_complete(m)
  expect_equal(ob_path_diagram(completed)@variances@label@label, v@label@label)
  # regressions count as coefficients too
  s <- ob_path_diagram("F =~ .8*a + .8*b\ny ~ .5*F")
  expect_equal(s@paths["y ~ F"]@label@label, ".50")
  expect_equal(s@variances["y ~~ y"]@label@label, ".75")
})

test_that("other coefficients in syntax are shown as given", {
  skip_on_cran()
  # values beyond 1 are not standardized, so the model is not completed
  dg <- ob_path_diagram("F =~ 1*a + 2*b + 1.5*c")
  # fixed coefficients show as written
  expect_equal(dg@paths@label@label, c("1", "2", "1.5"))
  expect_length(dg@variances@label, 0)
  # only some paths with coefficients: those are labeled
  part <- ob_path_diagram("F =~ .7*a + b")
  expect_equal(part@paths["F =~ a"]@label@label, "0.7")
  expect_length(part@paths["F =~ b"]@label, 0)
  # estimates = "none" still drops them
  expect_length(ob_path_diagram("F =~ 1*a + 2*b", estimates = "none")@paths@label, 0)
})

test_that("invalid syntax and impossible standardized models stop clearly", {
  expect_error(ob_path_diagram("F =~~ a +"), "must be valid lavaan model syntax")
  skip_if_not_installed("simstandard")
  expect_error(
    ob_path_diagram("F =~ .9*a + .95*b\nG =~ .9*c\nG ~ .8*F\nc ~ .9*F"),
    "could not complete it"
  )
})

test_that("loading labels are aligned by default, and the alignment can be removed", {
  skip_on_cran()
  dg <- ob_path_diagram(two_factor)
  # all loading labels at one height (the loadings join the same two layers)
  expect_length(unique(round(dg@paths@label@center@y, 6)), 1)
  expect_equal(dg@alignments[[1]]$ids, dg@paths@id)
  # align_loadings = FALSE leaves each label at the middle of its path
  plain <- ob_path_diagram(two_factor, align_loadings = FALSE)
  expect_gt(length(unique(round(plain@paths@label@center@y, 6))), 1)
  expect_length(plain@alignments, 0)
  # position = NULL removes the alignment, putting labels back
  off <- align_labels(dg, "loadings", position = NULL)
  expect_equal(off@paths@label@center@xy, plain@paths@label@center@xy)
  expect_length(off@alignments, 0)
  # removing some keeps the others aligned
  some <- align_labels(dg, starts_with("visual =~"), position = NULL)
  expect_equal(some@alignments[[1]]$ids, paste0("textual =~ x", 4:6))
  expect_length(unique(round(some@paths["textual =~ x4"]@label@center@y, 6)), 1)
  # a model without loadings, or without labels, is not affected
  expect_length(ob_path_diagram("y ~ x")@alignments, 0)
  expect_no_warning(ob_path_diagram("F =~ a + b"))
  expect_error(ob_path_diagram(two_factor, align_loadings = NA), "must be `TRUE` or `FALSE`")
})

test_that("paths of a diagram with arcs can be chosen by id", {
  skip_on_cran()
  m <- "ind60 =~ x1 + x2 + x3\ndem60 =~ y1 + y2 + y3 + y4\ndem65 =~ y5 + y6 + y7 + y8\ndem60 ~ ind60\ndem65 ~ ind60 + dem60"
  dg <- ob_path_diagram(lavaan::sem(m, data = lavaan::PoliticalDemocracy), columns = FALSE)
  expect_true(S7::S7_inherits(dg@paths, ob_shape_list))
  arc <- dg@paths["dem65 ~ ind60"]
  expect_true(S7::S7_inherits(arc, ob_arc))
  expect_equal(arc@id, "dem65 ~ ind60")
  ld <- dg@paths[c("ind60 =~ x1", "ind60 =~ x2")]
  expect_true(S7::S7_inherits(ld, ob_segment))
  expect_equal(ld@id, c("ind60 =~ x1", "ind60 =~ x2"))
})

test_that("arc covariances over skipped nodes do not warn about theta", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  # visual ~~ speed skips textual; arc_bend given as a default of the maker
  expect_no_warning(
    dg <- ob_path_diagram(fit, covariance = redefault(ob_covariance, arc_bend = 0.6))
  )
  # Bezier covariances still leave at a wider angle over skipped nodes
  bz <- ob_path_diagram(fit)
  r <- bz@recipes[["visual ~~ speed"]]
  expect_gt(path_geometry(bz, r)$theta, 45)
  # arc_bend set with restyle() also drops the computed theta
  r$settings$arc_bend <- 0.5
  expect_null(path_geometry(bz, r)$theta)
})


test_that("without variances, covariances leave from free sides, spread apart", {
  skip_on_cran()
  model <- "
  x4 ~ .3*x1 + .2*x2 + .1*x3
  x1 ~~ .4*x2 + .3*x3
  x2 ~~ .2*x3
  "
  none <- ob_path_diagram(model, residuals = "none")
  for (id in c("x1 ~~ x2", "x2 ~~ x3", "x1 ~~ x3")) {
    expect_equal(path_geometry(none, none@recipes[[id]])$theta, 90)
  }
  # each end is on a node's west side
  p <- none@covariances["x1 ~~ x2"]@p[[1]]
  ends <- p[c(1, length(p@x))]
  nodes <- none@observed[c("x1", "x2")]
  expect_equal(ends@x, nodes@west@x)
  # two covariances on a side are spread, nested: on x1 (top), the end
  # toward its neighbor x2 is below the end toward x3; on x2, the ends of
  # x1 ~~ x2 and x2 ~~ x3 are above and below the middle
  end_on <- function(dg, id, v) {
    g <- path_geometry(dg, dg@recipes[[id]])
    e <- path_cov_ends(dg, dg@recipes[[id]])
    if (e$a == v) g$x else g$y
  }
  x1 <- none@observed["x1"]
  x2 <- none@observed["x2"]
  expect_lt(end_on(none, "x1 ~~ x2", "x1")@y, x1@center@y)
  expect_gt(end_on(none, "x1 ~~ x3", "x1")@y, x1@center@y)
  expect_gt(end_on(none, "x1 ~~ x2", "x2")@y, x2@center@y)
  expect_lt(end_on(none, "x2 ~~ x3", "x2")@y, x2@center@y)
  # one covariance on a side: the middle
  one <- ob_path_diagram("x4 ~ .3*x1 + .2*x2\nx1 ~~ .4*x2", residuals = "none")
  expect_equal(
    end_on(one, "x1 ~~ x2", "x1")@y,
    one@observed["x1"]@center@y
  )
  # with variances on those sides, covariances leave from beside them, and one
  # between neighbors is nested inside one over a skipped node
  with_var <- ob_path_diagram(model)
  at <- \(id) abs(end_on(with_var, id, "x1")@y - with_var@observed["x1"]@center@y)
  expect_gt(at("x1 ~~ x3"), path_variance_width(with_var) / 2)
  expect_gt(at("x1 ~~ x2"), at("x1 ~~ x3"))
})

test_that("arc covariances on free sides end where Bezier covariances would", {
  skip_on_cran()
  model <- "
  x4 ~ .3*x1 + .2*x2 + .1*x3
  x1 ~~ .4*x2 + .3*x3
  x2 ~~ .2*x3
  "
  arc <- redefault(ob_covariance, arc_bend = 0.6)
  # free sides: the same ends as Bezier covariances, on the west sides
  none <- ob_path_diagram(model, residuals = "none", covariance = arc)
  bz <- ob_path_diagram(model, residuals = "none")
  g <- path_geometry(none, none@recipes[["x1 ~~ x2"]])
  gb <- path_geometry(bz, bz@recipes[["x1 ~~ x2"]])
  nodes <- none@observed[c("x1", "x2")]
  ends <- bind(c(g$x, g$y))
  expect_equal(ends@x, nodes@west@x)
  expect_equal(c(g$x@y, g$y@y), c(gb$x@y, gb$y@y))
  expect_null(g$theta)
  expect_s7_class(none@covariances["x1 ~~ x2"], ob_arc)
  # with variances: drawn between the nodes, as ob_covariance() draws it
  with_var <- ob_path_diagram(model, covariance = arc)
  g <- path_geometry(with_var, with_var@recipes[["x1 ~~ x2"]])
  expect_s7_class(g$x, ob_ellipse)
  expect_equal(g$x@center@xy, with_var@observed["x2"]@center@xy)
  expect_equal(g$y@center@xy, with_var@observed["x1"]@center@xy)
})

test_that("arc covariances lie on the circle through the nodes' centers", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  # the latent variables in a circle, as in fig-place in lavaan-diagrams.qmd
  dg <- ob_path_diagram(
    fit,
    residuals = "none",
    align_loadings = FALSE,
    covariance = redefault(ob_covariance, arc_bend = 0.544)
  ) |>
    place("latent", from = ob_point(), where = c(90, 210, 330), sep = 3)
  a <- dg@covariances["visual ~~ textual"]
  m <- ob_covariance(dg@latent["textual"], dg@latent["visual"], arc_bend = 0.544)
  expect_s7_class(a, ob_arc)
  expect_equal(a@center@xy, m@center@xy, ignore_attr = TRUE)
  expect_equal(a@radius, m@radius)
  # the circle passes through both centers
  for (v in c("visual", "textual")) {
    expect_equal(distance(a@center, dg@latent[v]@center), a@radius)
  }
  # and bulges away from the diagram's center
  chord_mid <- midpoint(dg@latent["visual"]@center, dg@latent["textual"]@center)
  expect_gt(distance(a@midpoint(), ob_point()), distance(chord_mid, ob_point()))
})

test_that("a variance moved with restyle() has its label beside the loop", {
  skip_on_cran()
  dg <- ob_path_diagram("x2 ~ .5*x1")
  just <- function(d, id) {
    lb <- d@variances[id]@label
    c(lb@hjust, lb@vjust)
  }
  # x1's variance is on its west side by default; its label is to the left
  expect_equal(just(dg, "x1 ~~ x1"), c(polar2just(degree(180), 1.2, "h"), polar2just(degree(180), 1.2, "v")))
  # moved to the north: the label is above the loop, for names, numbers,
  # and angles
  for (w in list("north", 90, degree(90))) {
    moved <- restyle(dg, "x1 ~~ x1", where = w)
    expect_equal(
      just(moved, "x1 ~~ x1"),
      c(polar2just(degree(90), 1.2, "h"), polar2just(degree(90), 1.2, "v"))
    )
  }
})

test_that("covariances without coefficients are drawn without labels", {
  skip_on_cran()
  dg <- ob_path_diagram("
   V3 ~ V1
   V2 ~ V1
   V4 ~ V1 + V2 + V3
   V2 ~~ V3
  ")
  expect_false(S7::S7_inherits(dg@covariances@label, ob_label))
  b <- ggplot2::ggplot_build(ggdiagram() + dg)
  expect_gt(length(b$data), 0)
})

test_that("named parameters are labeled with their names when there is no number", {
  skip_on_cran()
  label_of <- function(dg, part, id) {
    lb <- S7::prop(dg, part)[id]@label
    if (S7::S7_inherits(lb, ob_label)) lb@label else ""
  }
  dg <- ob_path_diagram("
   V3 ~ a * V1
   V2 ~ V1
   V4 ~ V1 + V2 + V3
   V2 ~~ c*V3
  ")
  expect_identical(label_of(dg, "paths", "V3 ~ V1"), "a")
  expect_identical(label_of(dg, "paths", "V2 ~ V1"), "")
  expect_identical(label_of(dg, "covariances", "V3 ~~ V2"), "c")
  # with some coefficients: numbers where given, names elsewhere
  dg <- ob_path_diagram("y ~ .5*x1 + b*x2")
  expect_identical(label_of(dg, "paths", "y ~ x1"), "0.5")
  expect_identical(label_of(dg, "paths", "y ~ x2"), "b")
  # a fitted model shows its estimates, not the names
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem("x4 ~ a*x1 + x2", data = lavaan::HolzingerSwineford1939)
  expect_match(label_of(ob_path_diagram(fit), "paths", "x4 ~ x1"), "^\\.[0-9]+$")
})

test_that("restyle() with color = NA hides only the chosen parts", {
  skip_on_cran()
  dg <- ob_path_diagram("y ~ .5*x1 + .3*x2\nx1 ~~ .2*x2")
  hidden <- restyle(dg, "x1 ~~ x1", color = NA)
  colors <- get_tibble_defaults(hidden@variances)$color
  ids <- hidden@variances@id
  expect_identical(colors[ids == "x1 ~~ x1"], "transparent")
  expect_false(anyNA(colors))
  expect_true(all(colors[ids != "x1 ~~ x1"] != "transparent"))
})

test_that("omit() removes parts and keeps them removed", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939
  )
  dg <- ob_path_diagram(fit)
  d2 <- omit(dg, c("visual ~~ textual", "x1 ~~ x1"))
  expect_false(any(c("visual ~~ textual", "x1 ~~ x1") %in% names(d2@recipes)))
  expect_null(d2@covariances)
  expect_false("x1 ~~ x1" %in% d2@variances@id)
  expect_length(d2@variances@id, length(dg@variances@id) - 1)
  # keywords and tidyselect
  expect_false(any(grepl("^x", omit(dg, "observed variances")@variances@id)))
  expect_identical(
    omit(dg, starts_with("visual =~"))@paths@id,
    c("textual =~ x4", "textual =~ x5", "textual =~ x6")
  )
  # moving a node does not bring them back
  moved <- place(d2, "x1", from = "visual", where = "left", sep = 3)
  expect_false("x1 ~~ x1" %in% moved@variances@id)
  # an error path takes its error node and label with it
  de <- omit(ob_path_diagram(fit, residuals = "error"), "e_x1 -> x1")
  expect_false("e_x1" %in% de@errors@id)
  expect_false("e_x1" %in% de@error_labels@id)
  expect_false("x1" %in% names(de@error_text))
  # unknown ids and other objects fail
  expect_error(omit(dg, "x9 ~~ x9"), "does not have")
  expect_error(omit(ob_circle(), "x"), "ob_path_diagram")
})

test_that("omit() removes labels and keeps what they are on", {
  skip_on_cran()
  model <- "F =~ .8*a + .7*b\nG =~ .6*c + .5*d\nF ~~ .3*G"
  dg <- ob_path_diagram(model)
  loadings <- c("F =~ a", "F =~ b", "G =~ c", "G =~ d")
  # the text drawn on each connector ("" for none)
  text_of <- \(d) unlist(lapply(c(d@paths, d@variances, d@covariances), \(p) {
    if (is.null(p)) return(NULL)
    vapply(unbind(p), \(o) {
      if (S7::S7_inherits(o@label, ob_label)) o@label@label else ""
    }, character(1)) |> stats::setNames(p@id)
  }))
  before <- text_of(dg)
  expect_true(all(nzchar(before[loadings])))
  o <- omit(dg, labels_of("loadings"))
  expect_equal(names(o@recipes), names(dg@recipes))
  expect_equal(unname(text_of(o)[loadings]), rep("", 4))
  others <- setdiff(names(before), loadings)
  expect_equal(text_of(o)[others], before[others])
  # keywords and ids choose the same labels
  expect_equal(omit(dg, "loading labels"), o)
  expect_equal(omit(dg, paste(loadings, "label")), o)
  one <- omit(dg, "F =~ a label")
  expect_equal(names(which(text_of(one) == "")), "F =~ a")
  expect_equal(names(which(text_of(omit(dg, labels_of("covariances"))) == "")), "F ~~ G")
  # with other parts, as well as with the paths of the labels
  both <- omit(dg, c(labels_of("loadings"), "variances"))
  expect_null(both@variances)
  expect_equal(unname(text_of(both)[loadings]), rep("", 4))
  gone <- omit(dg, c("F =~ a", "F =~ a label"))
  expect_equal(names(gone@recipes), setdiff(names(dg@recipes), "F =~ a"))
  # they stay removed when the diagram is redrawn, until given text
  expect_equal(unname(text_of(nudge(o, 1, 0, id = "a"))[loadings]), rep("", 4))
  expect_equal(unname(text_of(align_labels(o, "loadings", position = 0.6))[loadings]), rep("", 4))
  expect_equal(unname(text_of(restyle(o, "loadings", color = "red"))[loadings]), rep("", 4))
  expect_equal(text_of(restyle(o, "F =~ a", label = "new"))[["F =~ a"]], "new")
  # labels of variables cannot be removed
  expect_error(omit(dg, "latent labels"), "labels of variables")
  expect_error(omit(dg, "Q label"), "does not have")
})

test_that("omit() frees a side for covariances", {
  skip_on_cran()
  dg <- ob_path_diagram("y ~ .5*x1 + .3*x2\nx1 ~~ .2*x2")
  # beside the variances, and then in the middle of the side
  middles <- dg@observed[c("x1", "x2")]@center@y
  ends <- \(d) range(d@covariances["x1 ~~ x2"]@p[[1]]@y[c(1, 4)])
  expect_true(all(abs(ends(dg) - range(middles)) > 0.4))
  free <- omit(dg, c("x1 ~~ x1", "x2 ~~ x2"))
  expect_equal(ends(free), range(middles))
})

test_that("restyle() sets path and covariance ends at anchors that follow nodes", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939
  )
  dg <- ob_path_diagram(fit)
  end_xy <- function(d, id) {
    p2 <- d@paths[id]@p2
    c(p2@x, p2@y)
  }
  # a named anchor
  d1 <- restyle(dg, "visual =~ x1", to = "north")
  n1 <- d1@observed["x1"]@north
  expect_equal(end_xy(d1, "visual =~ x1"), c(n1@x, n1@y))
  # it follows the node
  d2 <- place(d1, "x1", from = "x2", where = "left", sep = 2)
  n2 <- d2@observed["x1"]@north
  expect_equal(end_xy(d2, "visual =~ x1"), c(n2@x, n2@y))
  # angles in any unit, or as numbers of degrees
  ends <- lapply(
    list(45, degree(45), radian(pi / 4), turn(1 / 8)),
    \(a) end_xy(restyle(dg, "visual =~ x1", to = a), "visual =~ x1")
  )
  expect_true(all(vapply(ends, \(e) isTRUE(all.equal(e, ends[[1]])), logical(1))))
  p45 <- dg@observed["x1"]@point_at(degree(45))
  expect_equal(ends[[1]], c(p45@x, p45@y))
  # `from` of a covariance is the first variable of its id
  d3 <- restyle(dg, "visual ~~ textual", from = "east")
  pts <- d3@covariances@p[[1]]
  e <- dg@latent["visual"]@east
  first_last <- pts[c(1, length(pts@x))]
  expect_true(any(abs(first_last@x - e@x) < 1e-8 & abs(first_last@y - e@y) < 1e-8))
  # unknown anchors fail, naming restyle()
  expect_error(
    restyle(dg, "visual =~ x1", to = "nowhere"),
    "anchor of the node"
  )
})

test_that("residuals and estimates take FALSE for \"none\", and refuse TRUE", {
  skip_on_cran()
  model <- "y ~ .5*x1 + .3*x2\nx1 ~~ .2*x2"
  expect_identical(
    names(ob_path_diagram(model, residuals = FALSE)@recipes),
    names(ob_path_diagram(model, residuals = "none")@recipes)
  )
  no_est <- ob_path_diagram(model, estimates = FALSE)
  expect_false(S7::S7_inherits(no_est@paths["y ~ x1"]@label, ob_label))
  expect_error(ob_path_diagram(model, residuals = TRUE), "cannot be `TRUE`")
  expect_error(ob_path_diagram(model, estimates = TRUE), "cannot be `TRUE`")
  expect_error(ob_path_diagram(model, residuals = "nope"), "residuals")
})

test_that("variables at the ends of a middle layer point their variances outward", {
  skip_on_cran()
  # left to right: the top of a middle layer points north, the bottom south,
  # and those between them south (to the side)
  dg <- ob_path_diagram("y1 ~ .3*x\ny2 ~ .3*x\ny3 ~ .3*x\nz ~ .2*y1 + .2*y2 + .2*y3")
  expect_identical(
    unlist(dg@outward[c("x", "y1", "y2", "y3", "z")]),
    c(x = 180, y1 = 90, y2 = 270, y3 = 270, z = 0)
  )
  # bottom to top: the left end of a middle layer points west
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "g =~ visual + textual + speed\nvisual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  out <- ob_path_diagram(fit)@outward
  expect_identical(
    unlist(out[c("visual", "textual", "speed")]),
    c(visual = 180, textual = 0, speed = 0)
  )
})

test_that("middle layers with three or more variables leave room for side variances", {
  skip_on_cran()
  model <- "y1 ~ .3*x\ny2 ~ .3*x\ny3 ~ .3*x\nz ~ .2*y1 + .2*y2 + .2*y3"
  gap <- function(dg) {
    y <- dg@layout$y[match(c("y1", "y2"), dg@layout$id)]
    abs(diff(y))
  }
  expect_equal(gap(ob_path_diagram(model, residuals = "none")), 2.4)
  expect_equal(gap(ob_path_diagram(model)), 2.4 + 1.75)
  expect_equal(gap(ob_path_diagram(model, residuals = "error")), 2.4 + 2.25)
  # two variables in a middle layer have no variable between them
  two <- ob_path_diagram("y1 ~ .3*x\ny2 ~ .3*x\nz ~ .2*y1 + .2*y2")
  expect_equal(gap(two), 2.4)
})

test_that("a path that would cross a variable bends around it", {
  skip_on_cran()
  dg <- ob_path_diagram("x4 ~ .4*x1\nx7 ~ .2*x1 + .2*x4")
  r <- dg@recipes[["x7 ~ x1"]]
  bend <- path_geometry(dg, r)$arc_bend
  expect_false(is.null(bend))
  # away from x4's variance (south): x1 -> x7 runs east, so north is left
  expect_lt(bend, 0)
  p <- part_objects(dg@paths)
  arc <- p[[match("x7 ~ x1", vapply(p, \(o) o@id, character(1)))]]
  expect_s7_class(arc, ob_arc)
  x4 <- dg@observed["x4"]
  expect_gt(arc@midpoint()@y, x4@north@y)
  # a path between variables on both sides of it stays straight
  lane <- ob_path_diagram("V3 ~ V1\nV2 ~ V1\nV4 ~ V1 + V2 + V3")
  expect_null(path_geometry(lane, lane@recipes[["V4 ~ V1"]])$arc_bend)
  # neighbors are not crossed
  expect_null(path_geometry(dg, dg@recipes[["x4 ~ x1"]])$arc_bend)
})

test_that("covariances use sides without variances", {
  skip_on_cran()
  # V3 (top) and V2 (bottom) of a middle layer have their variances north
  # and south, so their facing sides are free
  model <- "V3 ~ V1\nV2 ~ V1\nV4 ~ V1 + V2 + V3\nV2 ~~ V3"
  dg <- ob_path_diagram(model)
  e <- path_cov_ends(dg, dg@recipes[["V3 ~~ V2"]])
  expect_true(e$faces)
  expect_false(e$free)
  # a variance moved between them takes that side
  moved <- restyle(dg, "V3 ~~ V3", where = "south")
  expect_false(path_cov_ends(moved, moved@recipes[["V3 ~~ V2"]])$faces)
  # without room between them, the side toward V4 is used
  dg <- ob_path_diagram(model, node_spacing = 2.4)
  e <- path_cov_ends(dg, dg@recipes[["V3 ~~ V2"]])
  expect_false(e$faces)
  expect_true(e$free)
  # the variance moved onto that side takes it
  moved <- restyle(dg, "V3 ~~ V3", where = "east")
  expect_false(path_cov_ends(moved, moved@recipes[["V3 ~~ V2"]])$free)
})

test_that("label sizes are estimated from their characters", {
  sz <- label_size_estimate(c(".77", "0.55***", ""), em = 1)
  expect_equal(sz$width, c(0.278 + 2 * 0.556, 3 * 0.556 + 0.278 + 3 * 0.389, 0) + c(0.25, 0.25, 0))
  expect_equal(sz$height, c(1.45, 1.45, 0))
  # tags are not counted
  expect_equal(label_size_estimate("<i>a</i>", em = 1)$width, label_size_estimate("a", em = 1)$width)
})

test_that("wide loading labels move toward the indicators and widen the layer", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  gaps <- function(dg) {
    x <- sort(dg@layout$x[dg@layout$rank == 1])
    unique(round(diff(x), 6))
  }
  # labels that fit are left as they were
  plain <- ob_path_diagram(fit)
  expect_equal(gaps(plain), 2.4)
  expect_equal(plain@alignments[[1]]$position, 0.5)
  # wide labels move, then the layer widens, evenly and by at most half
  wide <- ob_path_diagram(fit, estimates = "est", signif = TRUE)
  expect_equal(wide@alignments[[1]]$position, 0.7)
  expect_length(gaps(wide), 1)
  expect_gt(gaps(wide), 2.4)
  expect_lte(gaps(wide), 3.6)
  # unaligned labels stay in the middle, so only the layer widens
  unaligned <- ob_path_diagram(fit, estimates = "est", signif = TRUE, align_loadings = FALSE)
  expect_length(unaligned@alignments, 0)
  expect_gte(gaps(unaligned), gaps(wide))
  # a layer of paths that run side by side has room for their heights
  right <- ob_path_diagram("y1 ~ .3*x\ny2 ~ .3*x\nz ~ .2*y1 + .2*y2")
  expect_equal(diff(sort(right@layout$y[right@layout$rank == 2])), 2.4)
})

test_that("intercepts written in the syntax are drawn as triangles", {
  skip_on_cran()
  dg <- ob_path_diagram("y ~ .4*x\ny ~ 2*1", residuals = "none")
  expect_s7_class(dg@intercepts, ob_intercept)
  expect_equal(dg@intercepts@id, "1_y")
  expect_equal(dg@intercepts@label@label, "1")
  expect_equal(dg@intercepts@fill, "white")
  expect_true("y ~1" %in% names(dg@recipes))
  p <- part_objects(dg@paths)
  ids <- vapply(p, \(o) o@id, character(1))
  path <- p[[match("y ~1", ids)]]
  expect_equal(path@label@label, "2.00")
  # with no variance, the triangle is on the outer side, the given distance
  # from the edge
  y <- dg@observed["y"]
  expect_equal(dg@intercepts@center@y, y@center@y)
  expect_gt(dg@intercepts@center@x, y@center@x)
  expect_equal(
    distance(y@east, dg@intercepts@point_at(degree(180))),
    path_intercept_sep
  )
  # the path runs from the triangle to the variable
  expect_equal(path@p2@x, y@east@x, tolerance = 0.05)
  # intercepts lavaan adds are not drawn unless asked for
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    meanstructure = TRUE
  )
  expect_null(ob_path_diagram(fit)@intercepts)
  all <- ob_path_diagram(fit, intercepts = TRUE)
  expect_equal(sort(all@intercepts@id), sort(paste0("1_", c("x1", "x2", "x3", "visual"))))
  expect_null(ob_path_diagram("y ~ x\ny ~ 1", intercepts = FALSE)@intercepts)
  expect_error(ob_path_diagram("y ~ x", intercepts = "yes"), "intercepts")
})

test_that("intercepts of growth models are drawn from a fit", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  m <- "i =~ 1*t1 + 1*t2 + 1*t3\ns =~ 0*t1 + 1*t2 + 2*t3\ni ~ 1\ns ~ 1"
  d <- lavaan::simulateData(
    "i =~ 1*t1 + 1*t2 + 1*t3\ns =~ 0*t1 + 1*t2 + 2*t3\ni ~ 5*1\ns ~ .5*1",
    sample.nobs = 200,
    seed = 1
  )
  fit <- lavaan::growth(m, d)
  dg <- ob_path_diagram(fit, estimates = "est")
  expect_equal(sort(dg@intercepts@id), c("1_i", "1_s"))
  # beside the variances (north), away from the middle of the diagram
  lat <- dg@latent
  tri <- dg@intercepts
  expect_gt(tri["1_i"]@center@y, lat["i"]@center@y)
  expect_lt(tri["1_i"]@center@x, lat["i"]@center@x)
  expect_gt(tri["1_s"]@center@x, lat["s"]@center@x)
  est <- lavaan::parameterEstimates(fit)
  lb <- vapply(part_objects(dg@paths), \(o) if (o@id == "i ~1") o@label@label else NA_character_, character(1))
  expect_equal(
    stats::na.omit(lb)[[1]],
    scales::number(est$est[est$lhs == "i" & est$op == "~1"], accuracy = 0.01)
  )
})

test_that("layers with intercepts beside variances are spaced for them", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    meanstructure = TRUE
  )
  gap <- function(dg) unique(round(diff(sort(dg@layout$x[dg@layout$rank == 1])), 6))
  expect_equal(gap(ob_path_diagram(fit)), 2.4)
  expect_equal(gap(ob_path_diagram(fit, intercepts = TRUE)), 3.4)
  # with no variances, the triangles go on the outer side, below
  expect_equal(gap(ob_path_diagram(fit, intercepts = TRUE, residuals = "none")), 2.4)
})

test_that("intercepts are restyled, omitted, and moved with their variables", {
  skip_on_cran()
  dg <- ob_path_diagram("y ~ .4*x\ny ~ 2*1\nx ~ 1")
  ids <- \(o) vapply(part_objects(o@paths), \(p) p@id, character(1))
  colors <- \(o) stats::setNames(
    vapply(part_objects(o@paths), \(p) p@color, character(1)),
    ids(o)
  )
  # the keyword chooses every intercept
  r <- restyle(dg, "intercepts", color = "firebrick")
  expect_equal(unname(colors(r)[c("y ~1", "x ~1")]), c("firebrick", "firebrick"))
  expect_false(identical(colors(r)[["y ~ x"]], "firebrick"))
  # omitting a path removes its triangle
  o <- omit(dg, "y ~1")
  expect_equal(o@intercepts@id, "1_x")
  expect_false("y ~1" %in% ids(o))
  # the triangle follows its variable, beside its turned variance
  m <- place(dg, "y", from = "x", where = "below", sep = 3)
  y <- m@observed["y"]
  tri <- m@intercepts["1_y"]
  expect_equal(m@outward$y, 270)
  expect_lt(tri@center@y, y@center@y)
  path <- part_objects(m@paths)[[match("y ~1", ids(m))]]
  expect_equal(path@p1@x, tri@center@x, tolerance = 1)
  # anchors work for intercepts
  a <- restyle(dg, "y ~1", to = "north")
  path <- part_objects(a@paths)[[match("y ~1", ids(a))]]
  expect_equal(path@p2, dg@observed["y"]@north)
})

test_that("intercepts in standardized syntax are kept apart from completion", {
  skip_if_not_installed("simstandard")
  pt <- path_partable("y ~ .4*x\ny ~ 2*1")
  expect_equal(pt$est[pt$lhs == "y" & pt$op == "~~" & pt$rhs == "y"], 0.84)
  ints <- attr(pt, "intercepts")
  expect_equal(ints$est[ints$lhs == "y"], 2)
})

test_that("unstandardized labels show fixed values as written and estimates with two decimals", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  model <- "
  i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
  s =~ 0*t1 + 0.5*t2 + 1.5*t3 + 3*t4
  i ~ 1
  s ~ 1
  "
  fit <- lavaan::growth(model, data = lavaan::Demo.growth)
  labels_by_id <- function(dg) {
    p <- part_objects(dg@paths)
    stats::setNames(
      vapply(p, \(o) if (S7::S7_inherits(o@label, ob_label)) o@label@label else "", character(1)),
      vapply(p, \(o) o@id, character(1))
    )
  }
  lb <- labels_by_id(ob_path_diagram(fit, estimates = "est", intercepts = TRUE))
  loadings <- c(paste("i =~", paste0("t", 1:4)), paste("s =~", paste0("t", 1:4)))
  expect_equal(unname(lb[loadings]), c("1", "1", "1", "1", "0", "0.5", "1.5", "3"))
  # the free means keep two decimals
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(
    unname(lb["i ~1"]),
    scales::number(pe$est[pe$lhs == "i" & pe$op == "~1"], accuracy = 0.01)
  )
  # the observed intercepts, fixed at 0, show as 0
  expect_equal(unname(lb["t1 ~1"]), "0")
  # free variances keep two decimals
  v <- ob_path_diagram(fit, estimates = "est")@variances@label@label
  expect_true(all(grepl("^-?[0-9]+\\.[0-9]{2}$", v)))
  # standardized labels are estimates, so they are not shown as fixed
  std <- labels_by_id(ob_path_diagram(fit))
  expect_equal(unname(std["s =~ t1"]), "0")
  expect_match(unname(std["s =~ t2"]), "^\\.[0-9]{2}$")
})

test_that("moving a node rechecks the bends of paths that are not attached to it", {
  skip_on_cran()
  m <- "
  i =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  g =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  a =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  "
  dg <- ob_path_diagram(m, layer_spacing = 7.5)
  # crowd the latent variables together (the layout keeps them apart)
  dg@latent@center <- ob_point(c(-2.4, 0, 2.4), dg@latent@center@y)
  arcs <- function(d) {
    p <- unbind(d@paths)
    ids <- vapply(p, \(o) o@id, character(1))
    sort(ids[vapply(p, \(o) S7::S7_inherits(o, ob_arc), logical(1))])
  }
  # the latent variables start close together, so the outer loadings
  # bend around the middle one
  expect_equal(arcs(dg), c("a =~ r_0", "i =~ r_5"))
  spread <- dg |>
    place("i", from = dg@observed[c("r_0", "r_1")]@bounding_box, where = "above", sep = 6) |>
    place("g", from = dg@observed[c("r_2", "r_3")]@bounding_box, where = "above", sep = 6) |>
    place("a", from = dg@observed[c("r_4", "r_5")]@bounding_box, where = "above", sep = 6)
  # g =~ r_5 bent around a where a was before it moved; once a moves, it
  # is straight again
  expect_length(arcs(spread), 0)
  # moving a node into the way of a path bends that path
  back <- spread
  back@latent["a"] <- dg@latent["a"]
  expect_true("g =~ r_5" %in% arcs(back))
})

test_that("restyle() sets properties of variables", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  dg <- ob_path_diagram(fit)
  # a keyword, a value for each variable, and a plain NA
  d1 <- restyle(dg, "latent", fill = c("red", "gold", "blue"), color = NA)
  expect_equal(d1@latent@fill, c("red", "gold", "blue"))
  expect_true(all(is.na(d1@latent@color)))
  # in the order chosen
  d2 <- restyle(dg, c("speed", "visual"), fill = c("blue", "red"))
  expect_equal(d2@latent[c("visual", "speed")]@fill, c("red", "blue"))
  expect_equal(d2@latent["textual"]@fill, dg@latent["textual"]@fill)
  # text replaces a label's text
  d3 <- restyle(d1, "visual", label = "Visual")
  expect_equal(d3@latent@label@label, c("Visual", "textual", "speed"))
  # connectors are not rebuilt for styles, so their own changes are kept
  dg2 <- dg
  dg2@paths["visual =~ x1"]@color <- "green"
  expect_equal(restyle(dg2, "x1", color = "gray40")@paths["visual =~ x1"]@color, "green")
  # a change of size redraws what is attached
  d4 <- restyle(dg, "x1", b = 1.5)
  expect_gt(d4@paths["visual =~ x1"]@p2@y, dg@paths["visual =~ x1"]@p2@y + 0.4)
  # variables and connectors together, with settings both accept
  d5 <- restyle(dg, c("visual", "visual =~ x1"), color = "red")
  expect_equal(d5@latent["visual"]@color, "red")
  expect_equal(d5@paths["visual =~ x1"]@color, "red")
  # kept when the variable moves
  d6 <- place(d1, "visual", from = "textual", where = "left", sep = 2)
  expect_equal(d6@latent["visual"]@fill, "red")
  # error nodes
  g <- ob_path_diagram("y ~ x", residuals = "error")
  expect_equal(restyle(g, "error nodes", fill = "gray90")@errors@fill, "gray90")
  # what cannot be done
  expect_error(restyle(dg, c("visual", "visual =~ x1"), looseness = 2), "cannot be set on variables")
  expect_error(restyle(dg, "visual", center = ob_point(0, 0)), "place")
  expect_error(restyle(dg, "latent", fill = c("a", "b")), "length 1 or one value")
  expect_error(omit(dg, "visual"), "only paths, variances, and covariances")
  expect_error(align_labels(dg, "visual"), "only paths, variances, and covariances")
  # tidyselect chooses connectors only
  d7 <- restyle(dg, starts_with("x1"), color = "red")
  expect_equal(d7@observed["x1"]@color, dg@observed["x1"]@color)
})

test_that("place() moves several variables at once", {
  skip_on_cran()
  m <- "
  i =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  s =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  a =~ r_0 + r_1 + r_2 + r_3 + r_4 + r_5
  "
  dg <- ob_path_diagram(m, layer_spacing = 7.5)
  boxes <- bind(c(
    dg@observed[c("r_0", "r_1")]@bounding_box,
    dg@observed[c("r_2", "r_3")]@bounding_box,
    dg@observed[c("r_4", "r_5")]@bounding_box
  ))
  one <- dg |>
    place("i", from = boxes[1], where = "above", sep = 6.5) |>
    place("s", from = boxes[2], where = "above", sep = 6.5) |>
    place("a", from = boxes[3], where = "above", sep = 6.5)
  all <- place(dg, c("i", "s", "a"), from = boxes, where = "above", sep = 6.5)
  # the same diagram as moving them one at a time
  expect_equal(all@layout, one@layout)
  expect_equal(part_objects(all@paths), part_objects(one@paths))
  expect_equal(part_objects(all@covariances), part_objects(one@covariances))
  # where and sep for each, and names in from
  f <- ob_path_diagram("F =~ x1 + x2 + x3")
  d <- place(f, c("x1", "x3"), from = "F", where = c("left", "right"), sep = 2)
  lay <- d@layout
  expect_lt(lay$x[lay$id == "x1"], lay$x[lay$id == "F"])
  expect_gt(lay$x[lay$id == "x3"], lay$x[lay$id == "F"])
  expect_equal(lay$y[lay$id == "x1"], lay$y[lay$id == "F"])
  # the names can be given without naming where
  expect_equal(place(f, c("x1", "x3"), from = "F")@layout, place(f, c("x1", "x3"), from = "F", where = "right")@layout)
  # errors
  expect_error(place(f, c("x1", "x1"), from = "F"), "more than once")
  expect_error(place(f, c("x1", "zz"), from = "F"), "zz")
  expect_error(place(f, c("x1", "x2", "x3"), from = boxes[1:2]), "one for each")
  expect_error(place(f, c("x1", "x2"), from = "F", sep = c(1, 2, 3)), "length 1 or one value")
})

test_that("restyle() gives each chosen connector its own value of a vector", {
  skip_on_cran()
  dg <- ob_path_diagram("i =~ r_0 + r_1\ns =~ r_0 + r_1\na =~ r_0 + r_1")
  ids <- paste(c("i", "s", "a"), "~~", c("i", "s", "a"))
  d <- restyle(dg, "latent variances", color = c("red", "gold", "blue"))
  expect_equal(d@variances[ids]@color, c("red", "gold", "blue"))
  # in the order chosen
  d <- restyle(dg, rev(ids), color = c("red", "gold", "blue"))
  expect_equal(d@variances[ids]@color, c("blue", "gold", "red"))
  # one value goes to all
  d <- restyle(dg, "latent variances", color = "red")
  expect_equal(d@variances[ids]@color, rep("red", 3))
})

test_that("restyle() styles labels with label keywords", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939
  )
  dg <- ob_path_diagram(fit)
  d <- restyle(dg, "latent labels", color = "white")
  expect_equal(d@latent@label@color, c("white", "white"))
  expect_equal(d@observed@label@color, dg@observed@label@color)
  expect_equal(restyle(dg, "latent labels", color = c("red", "blue"))@latent@label@color, c("red", "blue"))
  # estimates keep their style when the diagram is redrawn
  d <- restyle(dg, "loading labels", color = "firebrick", size = 9)
  lb <- d@paths["visual =~ x2"]@label
  expect_equal(c(lb@color, lb@size), c("firebrick", "9"))
  moved <- place(d, "x2", from = "visual", where = "left", sep = 2)
  expect_equal(moved@paths["visual =~ x2"]@label@color, "firebrick")
  expect_equal(moved@variances["x2 ~~ x2"]@label@color, dg@variances["x2 ~~ x2"]@label@color)
  # error labels keep their style when their node moves
  e <- restyle(ob_path_diagram(fit, residuals = "error"), "error labels", color = "gray50")
  e <- place(e, "x1", from = "visual", where = "left", sep = 2)
  expect_equal(unique(e@error_labels@color), "gray50")
  # labels and variables together
  both <- restyle(dg, c("latent", "latent labels"), color = "navy")
  expect_equal(both@latent["visual"]@color, "navy")
  expect_equal(both@latent["visual"]@label@color, "navy")
  # what labels cannot take
  expect_error(restyle(dg, "latent labels", looseness = 2), "not a property of labels")
  expect_error(restyle(dg, "latent labels", center = ob_point()), "cannot be set on labels")
  expect_error(restyle(dg, "latent labels", color = c("a", "b", "c")), "one value for each")
})

test_that("restyle() gives each chosen part its own gradient from a list", {
  skip_on_cran()
  dg <- ob_path_diagram("i =~ r_0 + r_1\ns =~ r_0 + r_1\na =~ r_0 + r_1\ni ~~ s + a\ns ~~ a")
  grad_of <- \(d) lapply(part_objects(d@covariances), \(o) unlist(o@gradient))
  d <- restyle(dg, "covariances", gradient = list(c("red", "gold"), c("red", "blue"), c("gold", "blue")))
  expect_equal(grad_of(d), list(c("red", "gold"), c("red", "blue"), c("gold", "blue")))
  # elements wrapped in lists too
  d2 <- restyle(dg, "covariances", gradient = list(list(c("red", "gold")), list(c("red", "blue")), list(c("gold", "blue"))))
  expect_equal(grad_of(d2), grad_of(d))
  # a vector is one gradient for all, even with as many parts as colors
  d3 <- restyle(dg, c("i ~~ s", "i ~~ a"), gradient = c("red", "gold"))
  expect_equal(grad_of(d3)[1:2], list(c("red", "gold"), c("red", "gold")))
})

test_that("covariances of latent variables leave as beside variances without residuals", {
  skip_on_cran()
  m <- "F1 =~ a + b\nF2 =~ c + d\nF3 =~ e + f\nF1 ~~ F2 + F3\nF2 ~~ F3"
  leaves_at <- function(dg, id) {
    cv <- dg@covariances[id]
    xy <- cv@p[[1]]@xy
    ends <- strsplit(id, " ~~ ")[[1]]
    start <- dg@latent[ends]
    # the angle from the line between the nodes at which the curve leaves
    # the first node it is drawn from
    k <- which.min(c(
      sum((xy[1, ] - c(start[1]@center@x, start[1]@center@y))^2) - start[1]@radius^2,
      sum((xy[1, ] - c(start[2]@center@x, start[2]@center@y))^2) - start[2]@radius^2
    )^2)
    from <- start[k]@center
    to <- start[3 - k]@center
    a <- atan2(xy[1, 2] - from@y, xy[1, 1] - from@x) * 180 / pi
    line <- atan2(to@y - from@y, to@x - from@x) * 180 / pi
    unname(abs(((a - line + 180) %% 360) - 180))
  }
  none <- ob_path_diagram(m, residuals = "none")
  with <- ob_path_diagram(m)
  # neighbors at 45 degrees, and the one over F2 wider, as with variances
  expect_equal(leaves_at(none, "F1 ~~ F2"), 45, tolerance = 1e-6)
  expect_equal(leaves_at(none, "F1 ~~ F3"), leaves_at(with, "F1 ~~ F3"), tolerance = 1e-6)
  expect_gt(leaves_at(none, "F1 ~~ F3"), 45)
  # observed variables without residuals still use their free sides
  obs <- ob_path_diagram("y ~ x1 + x2\nx1 ~~ x2", residuals = "none")
  r <- obs@recipes[["x1 ~~ x2"]]
  expect_true(path_cov_ends(obs, r)$free)
})

test_that("ob_path_diagram() keeps large nodes apart, and node_sep and layer_sep set the gaps", {
  skip_on_cran()
  m <- "F =~ a + b + c\nG =~ d + e"
  wide <- redefault(ob_rectangle, width = 2.5, height = 1.5)
  tall <- redefault(ob_ellipse, a = 1.5, b = 1)
  gaps <- function(dg, ids) diff(sort(dg@layout$x[match(ids, dg@layout$id)]))
  rank_gap <- function(dg) diff(sort(unique(dg@layout$y)))

  # by default, nodes are 0.4 apart at their edges, and layers 2.55
  dg <- ob_path_diagram(m, residuals = "none")
  expect_equal(gaps(dg, c("a", "b", "c")), c(2.4, 2.4))
  expect_equal(rank_gap(dg), 1 + path_latent_half + 2.55)
  # wider nodes keep the gap
  dg <- ob_path_diagram(m, residuals = "none", observed = wide)
  expect_equal(gaps(dg, c("a", "b", "c")), c(2.9, 2.9))

  # distances between centers instead, as before; nodes too wide for
  # node_spacing are spread to the least gap
  dg <- ob_path_diagram(m, residuals = "none", node_spacing = 2.4, layer_spacing = 5)
  expect_equal(gaps(dg, c("a", "b", "c")), c(2.4, 2.4))
  expect_equal(rank_gap(dg), 5)
  dg <- ob_path_diagram(m, residuals = "none", observed = wide, node_spacing = 2.4)
  expect_equal(gaps(dg, c("a", "b", "c")), c(2.7, 2.7))
  expect_error(ob_path_diagram(m, node_sep = 1, node_spacing = 3), "not both")
  expect_error(ob_path_diagram(m, layer_sep = 1, layer_spacing = 3), "not both")
  expect_error(ob_path_diagram(m, node_spacing = "a"), "node_spacing")

  # node_sep is the distance between edges; layer_sep between layers
  dg <- ob_path_diagram(m, residuals = "none", observed = wide, latent = tall, node_sep = 0.5, layer_sep = 2)
  expect_equal(gaps(dg, c("a", "b", "c")), c(3, 3))
  expect_equal(rank_gap(dg), 0.75 + 2 + 1)
  expect_true(all(gaps(dg, c("F", "G")) >= 3 + 0.5))

  # with layers as columns, heights are along the layer
  dg <- ob_path_diagram(m, residuals = "none", direction = "right", observed = wide, node_sep = 0.5, layer_sep = 2)
  y <- sort(dg@layout$y[dg@layout$id %in% c("a", "b", "c")])
  expect_equal(diff(y), c(2, 2))
  expect_equal(diff(sort(unique(dg@layout$x))), 1.25 + 2 + path_latent_half)

  expect_error(ob_path_diagram(m, node_sep = -1), "node_sep")
  expect_error(ob_path_diagram(m, layer_sep = "a"), "layer_sep")
})

test_that("ob_path_diagram() takes a function or formula in labels", {
  skip_on_cran()
  m <- "Visual =~ x_1 + x_2\nSpeed =~ x_3 + x_4"
  node_labels <- function(dg) {
    c(
      stats::setNames(dg@observed@label@label, dg@observed@id),
      stats::setNames(dg@latent@label@label, dg@latent@id)
    )
  }
  dg <- ob_path_diagram(m, labels = \(x) gsub("_", " ", x))
  expect_equal(unname(node_labels(dg)[c("x_1", "Visual")]), c("x 1", "Visual"))
  dg <- ob_path_diagram(m, labels = ~ toupper(.x))
  expect_equal(unname(node_labels(dg)[c("x_3", "Speed")]), c("X_3", "SPEED"))
  # the function sees all names at once; NA keeps the name
  dg <- ob_path_diagram(m, labels = \(x) ifelse(startsWith(x, "x"), paste0("y", seq_along(x)), NA))
  expect_equal(unname(node_labels(dg)["Visual"]), "Visual")
  y <- node_labels(dg)[paste0("x_", 1:4)]
  expect_true(all(grepl("^y[0-9]$", y)) && !anyDuplicated(y))
  # a named vector works as before
  dg <- ob_path_diagram(m, labels = c(x_2 = "Second"))
  expect_equal(unname(node_labels(dg)[c("x_2", "x_1")]), c("Second", "x_1"))
  expect_error(ob_path_diagram(m, labels = \(x) x[1]), "one label for each variable")
  expect_error(ob_path_diagram(m, labels = \(x) seq_along(x)), "one label for each variable")
  expect_error(ob_path_diagram(m, labels = "a"), "named character vector or a function")
})

test_that("ob_path_diagram() applies path_labels to the text of connector labels", {
  skip_on_cran()
  m <- "xi_1 =~ x_1 + x_2\neta_1 =~ y_1 + y_2\neta_1 ~ gamma_1 * xi_1\nxi_1 ~~ phi_1 * xi_1"
  label_text <- function(dg, part) {
    obs <- unbind(S7::prop(dg, part))
    stats::setNames(
      vapply(obs, \(o) if (S7::S7_inherits(o@label, ob_label)) o@label@label else NA_character_, character(1)),
      vapply(obs, \(o) o@id, character(1))
    )
  }
  dg <- ob_path_diagram(m, path_labels = replace_greek_text)
  expect_equal(unname(label_text(dg, "paths")["eta_1 ~ xi_1"]), "γ_1")
  expect_equal(unname(label_text(dg, "variances")["xi_1 ~~ xi_1"]), "φ_1")
  # the text is kept when the diagram is redrawn
  moved <- place(dg, "eta_1", where = "right", from = "xi_1", sep = 3)
  expect_equal(unname(label_text(moved, "paths")["eta_1 ~ xi_1"]), "γ_1")
  # a formula, NA to keep a label, and error labels
  dg <- ob_path_diagram(m, path_labels = ~ ifelse(.x == "gamma_1", NA, toupper(.x)))
  expect_equal(unname(label_text(dg, "paths")["eta_1 ~ xi_1"]), "gamma_1")
  expect_equal(unname(label_text(dg, "variances")["xi_1 ~~ xi_1"]), "PHI_1")
  expect_error(ob_path_diagram(m, path_labels = "a"), "path_labels")
  expect_error(ob_path_diagram(m, path_labels = \(x) x[1]), "one label for each label")
})

test_that("restyle() sets the text of labels chosen with label keywords", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  m <- "xi_1 =~ x_1 + x_2\neta_1 =~ y_1 + y_2\neta_1 ~ gamma_1 * xi_1\nxi_1 ~~ phi_1 * xi_1"
  label_text <- function(dg, part) {
    obs <- unbind(S7::prop(dg, part))
    stats::setNames(
      vapply(obs, \(o) if (S7::S7_inherits(o@label, ob_label)) o@label@label else NA_character_, character(1)),
      vapply(obs, \(o) o@id, character(1))
    )
  }
  dg <- ob_path_diagram(m)
  d <- restyle(dg, c("regression labels", "variance labels"), label = replace_greek_text)
  expect_equal(unname(label_text(d, "paths")["eta_1 ~ xi_1"]), "\u03b3_1")
  expect_equal(unname(label_text(d, "variances")["xi_1 ~~ xi_1"]), "\u03c6_1")
  # kept when redrawn, with styles set before
  d <- restyle(d, "regression labels", color = "red")
  d <- place(d, "eta_1", where = "right", from = "xi_1", sep = 3)
  p <- unbind(d@paths)[[which(d@paths@id == "eta_1 ~ xi_1")]]
  expect_equal(p@label@label, "\u03b3_1")
  expect_equal(p@label@color, "red")
  # text, one for all or one each, and NA to keep
  d <- restyle(dg, "regression labels", label = "b")
  expect_equal(unname(label_text(d, "paths")["eta_1 ~ xi_1"]), "b")
  d <- restyle(dg, "latent labels", label = c("Xi", NA))
  expect_setequal(d@latent@label@label, c("Xi", "eta_1"))
  # node labels with a formula
  d <- restyle(dg, "observed labels", label = ~ toupper(.x))
  expect_setequal(d@observed@label@label, c("X_1", "X_2", "Y_1", "Y_2"))
  # error labels, kept when the error nodes move
  de <- ob_path_diagram(lavaan::lavaanify("F =~ a_1 + a_2\na_1 ~~ theta_1 * a_1"), residuals = "error")
  d <- restyle(de, "error labels", label = replace_greek_text)
  expect_true("\u03b8_1" %in% d@error_labels@label)
  d <- place(d, "a_1", where = "left", from = "a_2", sep = 2)
  expect_true("\u03b8_1" %in% d@error_labels@label)
  expect_error(restyle(dg, "regression labels", label = list(1)), "must be text")
  expect_error(restyle(dg, "regression labels", label = \(x) x[0]), "one label for each label")
})

test_that("restyle() moves labels along paths with position", {
  skip_on_cran()
  m <- "F =~ l_1 * a + l_2 * b\nG =~ c + d\nG ~ g_1 * F"
  dg <- ob_path_diagram(m)
  share <- function(d, id) {
    o <- unbind(d@paths)[[which(d@paths@id == id)]]
    ends <- rbind(c(o@p1@x, o@p1@y), c(o@p2@x, o@p2@y))
    lab <- c(o@label@center@x, o@label@center@y)
    sqrt(sum((lab - ends[1, ])^2)) / sqrt(sum((ends[2, ] - ends[1, ])^2))
  }
  d <- restyle(dg, "regression labels", position = 0.25)
  expect_equal(share(d, "G ~ F"), 0.25, tolerance = 1e-6)
  # loadings are aligned by default; a position takes them out of it
  d <- restyle(dg, "loading labels", position = 0.25)
  expect_equal(share(d, "F =~ a"), 0.25, tolerance = 1e-6)
  expect_equal(share(d, "F =~ b"), 0.25, tolerance = 1e-6)
  # and the position is kept when the diagram is redrawn
  d <- place(d, "F", where = "left", from = "G", sep = 4)
  expect_equal(share(d, "F =~ a"), 0.25, tolerance = 1e-6)
})

test_that("restyle() chooses the label of one part with its id and \" label\"", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  m <- "F =~ l_1 * a + l_2 * b\nG =~ c + d\nG ~ g_1 * F\nF ~~ p_1 * F"
  dg <- ob_path_diagram(m)
  path_of <- \(d, id) unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == id)]]
  d <- restyle(dg, "path labels", position = 0.45) |>
    restyle("F =~ a label", position = 0.65, color = "red")
  expect_equal(path_of(d, "F =~ a")@label@position, 0.65)
  expect_equal(path_of(d, "F =~ a")@label@color, "red")
  expect_equal(path_of(d, "F =~ b")@label@position, 0.45)
  expect_equal(path_of(d, "G ~ F")@label@position, 0.45)
  # several at once, mixed with keywords, and a variance, by text
  d <- restyle(dg, c("G ~ F label", "F ~~ F label"), label = "x")
  expect_equal(path_of(d, "G ~ F")@label@label, "x")
  expect_equal(d@variances@label@label[d@variances@id == "F ~~ F"], "x")
  # a variable's label
  d <- restyle(dg, "G label", color = "blue")
  expect_equal(d@latent@label@color[d@latent@id == "G"], "blue")
  # the residual variance beside an error node
  de <- ob_path_diagram(lavaan::lavaanify("F =~ a + b\na ~~ t_1 * a"), residuals = "error")
  d <- restyle(de, "e_a label", label = "theta")
  expect_true("theta" %in% d@error_labels@label)
  expect_error(restyle(dg, "H label", color = "red"), "the label of one")
})

test_that("place() carries variables along with `with`, and nudge() moves them", {
  skip_on_cran()
  m <- "F =~ a + b + c\nG =~ d + e\nG ~ F"
  dg <- ob_path_diagram(m)
  dg@observed@fill <- "gold"
  xy <- \(d, v) unlist(d@layout[match(v, d@layout$id), c("x", "y")])
  shift <- \(d, v) xy(d, v) - xy(dg, v)
  d <- place(dg, "F", from = "G", where = "right", sep = 4, with = "indicators")
  for (v in c("a", "b", "c")) expect_equal(shift(d, v), shift(d, "F"))
  expect_equal(shift(d, "d"), c(x = 0, y = 0))
  # the moved variable and its indicators keep their distance from it
  expect_equal(xy(d, "F") - xy(d, "a"), xy(dg, "F") - xy(dg, "a"))
  # names, and a list with one set for each variable moved
  d <- place(dg, c("F", "G"), from = c("G", "F"), where = "above", sep = 1, with = list("a", c("d", "e")))
  expect_equal(shift(d, "a"), shift(d, "F"))
  expect_equal(shift(d, "e"), shift(d, "G"))
  expect_equal(shift(d, "b"), c(x = 0, y = 0))
  # a variable that is moved itself is not carried
  d <- place(dg, c("F", "a"), from = "G", where = c("right", "left"), sep = 1, with = list("a", NULL))
  expect_equal(xy(d, "a"), xy(place(dg, "a", from = "G", where = "left", sep = 1), "a"))
  expect_error(place(dg, "F", from = "G", with = "z"), "must name variables")
  expect_error(place(dg, c("F", "G"), from = "a", with = c("a", "b")), "indicators")

  d <- nudge(dg, 2, 1, id = "F", with = "indicators")
  for (v in c("F", "a", "b", "c")) expect_equal(shift(d, v), c(x = 2, y = 1))
  expect_equal(shift(d, "d"), c(x = 0, y = 0))
  expect_equal(d@observed@fill, rep("gold", 5))
  d <- nudge(dg, ob_point(0, -1))
  for (v in dg@layout$id) expect_equal(shift(d, v), c(x = 0, y = -1))
  d <- nudge(dg, y = 3, id = "e")
  expect_equal(shift(d, "e"), c(x = 0, y = 3))
  # the paths are redrawn to the moved node
  p <- unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == "G =~ e")]]
  expect_lt(abs(p@p2@y - (xy(d, "e")[["y"]] + 1)), 0.5)
  expect_error(nudge(dg, 1, 1, id = "z"), "must name variables")
})

test_that("arrange_indicators() puts indicators in a row on one side", {
  skip_on_cran()
  m <- "xi =~ x1 + x2 + x3\neta =~ y1 + y2 + y3 + x3\neta ~ xi"
  dg <- ob_path_diagram(m, direction = "right") |>
    place("eta", from = "xi", where = "right", sep = 4)
  xy <- \(d, v) unlist(d@layout[match(v, d@layout$id), c("x", "y")])
  d <- arrange_indicators(dg, c("xi", "eta"), where = c("below", "above"), layer_sep = 2, node_sep = 0.5)
  lat <- d@latent["xi"]
  # below: a row, left to right in model order, centered, `sep` from the edge
  x <- vapply(c("x1", "x2", "x3"), \(v) xy(d, v)[["x"]], 1)
  y <- vapply(c("x1", "x2", "x3"), \(v) xy(d, v)[["y"]], 1)
  expect_equal(unname(diff(x)), c(2.5, 2.5))
  expect_equal(mean(x), lat@center@x)
  expect_equal(unname(y), rep(lat@center@y - lat@radius - 2 - 1, 3))
  # x3 is an indicator of both, and is placed with xi, the first
  y_eta <- vapply(c("y1", "y2", "y3"), \(v) xy(d, v)[["y"]], 1)
  expect_true(all(y_eta > d@latent["eta"]@center@y))
  expect_equal(xy(d, "x3")[["y"]], y[[3]])
  # a column to the right reads top to bottom
  d <- arrange_indicators(dg, "eta", where = "right")
  y <- vapply(c("y1", "y2", "y3", "x3"), \(v) xy(d, v)[["y"]], 1)
  expect_true(all(diff(y) < 0))
  expect_true(all(vapply(c("y1", "y2"), \(v) xy(d, v)[["x"]], 1) > d@latent["eta"]@center@x))
  expect_error(arrange_indicators(dg, "x1"), "latent variables")
  expect_error(arrange_indicators(dg, c("xi", "eta"), where = c("left", "right", "up")), "where")
  expect_error(arrange_indicators(1, "xi"), "ob_path_diagram")
})

test_that("place() takes a function or formula of the diagram as from", {
  skip_on_cran()
  m <- "F =~ a + b\nG =~ c + d\nH =~ e + f"
  dg <- ob_path_diagram(m)
  xy <- \(d, v) unlist(d@layout[match(v, d@layout$id), c("x", "y")])
  # the function sees the diagram after the earlier steps of the chain
  d <- dg |>
    place("F", from = "H", where = "right", sep = 3) |>
    place("G", from = ~ midpoint(.x@latent["F"], .x@latent["H"]), where = "above", sep = 1)
  stepwise <- place(dg, "F", from = "H", where = "right", sep = 3)
  expected <- place(stepwise, "G", from = midpoint(stepwise@latent["F"], stepwise@latent["H"]), where = "above", sep = 1)
  expect_equal(xy(d, "G"), xy(expected, "G"))
  expect_equal(xy(d, "G")[["x"]], mean(c(xy(d, "F")[["x"]], xy(d, "H")[["x"]])))
  # a function, and names returned by it
  d2 <- place(dg, "F", from = \(x) x@latent["H"], where = "below", sep = 2)
  expect_equal(xy(d2, "F"), xy(place(dg, "F", from = "H", where = "below", sep = 2), "F"))
  d3 <- place(dg, "F", from = \(x) "H", where = "below", sep = 2)
  expect_equal(xy(d3, "F"), xy(d2, "F"))
})

test_that("place(), nudge(), and arrange_indicators() choose variables with keywords and selections", {
  skip_on_cran()
  m <- "F =~ a1 + a2\nG =~ b1 + b2"
  dg <- ob_path_diagram(m)
  xy <- \(d, v) unlist(d@layout[match(v, d@layout$id), c("x", "y")])
  # nudge(): a selection, a keyword, and names in a variable
  d <- nudge(dg, 0, 1, id = starts_with("a"))
  expect_equal(xy(d, "a1")[["y"]], xy(dg, "a1")[["y"]] + 1)
  expect_equal(xy(d, "b1")[["y"]], xy(dg, "b1")[["y"]])
  d <- nudge(dg, 2, 0, id = "latent")
  expect_equal(xy(d, "G")[["x"]], xy(dg, "G")[["x"]] + 2)
  expect_equal(xy(d, "a1")[["x"]], xy(dg, "a1")[["x"]])
  v <- c("b1", "b2")
  d <- nudge(dg, 0, -1, id = v)
  expect_equal(xy(d, "b2")[["y"]], xy(dg, "b2")[["y"]] - 1)
  d <- nudge(dg, 1, 0, id = c(a1:a2))
  expect_equal(xy(d, "a2")[["x"]], xy(dg, "a2")[["x"]] + 1)
  # place(): bare names keep their order for one `from` each
  d <- place(dg, c(G, F), from = c("a1", "b1"), where = "below", sep = 1)
  expect_equal(xy(d, "G")[["x"]], xy(dg, "a1")[["x"]])
  expect_equal(xy(d, "F")[["x"]], xy(dg, "b1")[["x"]])
  d1 <- place(dg, starts_with("b"), from = "F", where = "left", sep = 1)
  d2 <- place(dg, c("b1", "b2"), from = "F", where = "left", sep = 1)
  expect_equal(d1@layout, d2@layout)
  d1 <- place(dg, "observed", from = "F", where = "above")
  expect_true(all(vapply(c("a1", "b2"), \(v) xy(d1, v)[["y"]], 1) > xy(dg, "F")[["y"]]))
  # the ids given in `sep` when `where` is named
  d1 <- place(dg, from = "F", where = "left", ends_with("2"))
  expect_true(xy(d1, "b2")[["x"]] < xy(dg, "F")[["x"]])
  # arrange_indicators(): all latent variables by default, and a selection
  d1 <- arrange_indicators(dg)
  d2 <- arrange_indicators(dg, c("F", "G"))
  expect_equal(d1@layout, d2@layout)
  d1 <- arrange_indicators(dg, c(G, F), where = c("above", "below"))
  expect_true(xy(d1, "b1")[["y"]] > xy(d1, "G")[["y"]])
  expect_true(xy(d1, "a1")[["y"]] < xy(d1, "F")[["y"]])
  expect_error(arrange_indicators(dg, starts_with("a")), "latent variables")
  expect_error(arrange_indicators(dg, "observed"), "latent variables")
  expect_error(nudge(dg, 1, 1, id = starts_with("z")), "No variables were chosen")
  expect_error(nudge(dg, 1, 1, id = c("F", "latent")), "more than once")
  expect_error(nudge(dg, 1, 1, id = c(zz, F)), "Could not choose")
  # a selection in `where` cannot be evaluated by testthat's backtrace
  # (S7 passes it as a promise), so its message is caught first
  msg <- \(code) tryCatch(code, error = conditionMessage)
  expect_match(msg(place(dg, zz, from = "F")), "Could not choose")
  expect_match(msg(place(dg, starts_with("a"), from = "nope")), "must be the name of a variable")
  expect_match(msg(place(dg, from = "F", where = "nowhere", starts_with("a"))), "nowhere")
})

test_that("id can be a call that gives names, such as names(cols)", {
  skip_on_cran()
  m <- "Gv =~ x1 + x2 + x3\nGs =~ x7 + x8 + x9\ng =~ Gv + Gs"
  fit <- suppressWarnings(lavaan::sem(m, data = lavaan::HolzingerSwineford1939))
  dg <- ob_path_diagram(fit)
  cols <- c(Gv = "red", Gs = "blue", g = "green")
  r <- restyle(dg, names(cols), fill = cols)
  expect_equal(r@latent@fill[match(names(cols), r@latent@id)], unname(cols))
  v <- c("Gv", "Gs")
  r <- restyle(dg, all_of(v), fill = "gray")
  expect_equal(r@latent@fill[match(c(v, "g"), r@latent@id)], c("gray", "gray", NA))
  r <- restyle(dg, paste0("G", "v"), fill = "gold")
  expect_equal(r@latent@fill[r@latent@id == "Gv"], "gold")
  # tidyselect helpers still choose by id
  r <- restyle(dg, starts_with("Gv =~"), color = "red")
  expect_true("red" %in% r@paths@color)
  expect_no_error(nudge(dg, 1, 0, id = setdiff(names(cols), "g")))
})

test_that("restyle() gives each chosen part one color of a class_color", {
  skip_on_cran()
  m <- "Gv =~ x1 + x2 + x3\nGs =~ x7 + x8 + x9"
  fit <- suppressWarnings(lavaan::sem(m, data = lavaan::HolzingerSwineford1939))
  dg <- ob_path_diagram(fit)
  cols <- class_color(c("red", "blue"))
  r <- expect_no_warning(restyle(dg, c("Gv label", "Gs label"), color = cols))
  expect_equal(r@latent@label@color[match(c("Gv", "Gs"), r@latent@id)], c("#FF0000", "#0000FF"))
  r <- restyle(dg, "latent variances", color = cols)
  expect_equal(length(r@variances@id), length(dg@variances@id))
  expect_equal(r@variances@color[match(c("Gv ~~ Gv", "Gs ~~ Gs"), r@variances@id)], c("#FF0000", "#0000FF"))
})

test_that("relationship selectors choose parts by their place in the model", {
  skip_on_cran()
  m <- "Gv =~ x1 + x2 + x3 + x9\nGs =~ x9 + x8 + x7\ng =~ Gv + Gs\nx1 ~~ x2"
  fit <- suppressWarnings(lavaan::sem(m, data = lavaan::HolzingerSwineford1939))
  dg <- ob_path_diagram(fit, residuals = "error")
  pick <- function(id) path_select(dg, rlang::enquo(id), nodes = TRUE)
  # x9 loads more on Gs than on Gv
  ld <- dg@data[dg@data$op == "=~" & dg@data$rhs == "x9", ]
  expect_gt(ld$std.all[ld$lhs == "Gs"], ld$std.all[ld$lhs == "Gv"])
  expect_equal(pick(indicators_of("Gv")), c("x1", "x2", "x3", "x9"))
  expect_equal(pick(indicators_of("Gv", primary = TRUE)), c("x1", "x2", "x3"))
  expect_equal(pick(indicators_of("Gv", primary = FALSE)), "x9")
  expect_equal(pick(factors_of("x9")), c("Gv", "Gs"))
  expect_equal(pick(factors_of("x9", primary = TRUE)), "Gs")
  expect_equal(pick(indicators_of("g")), c("Gv", "Gs"))
  expect_equal(pick(loadings_of(primary = FALSE)), "Gv =~ x9")
  expect_equal(pick(loadings_of("x9")), c("Gv =~ x9", "Gs =~ x9"))
  expect_equal(pick(paths_to("x9")), c("Gv =~ x9", "Gs =~ x9", "e_x9 -> x9"))
  expect_equal(pick(paths_from("g")), c("g =~ Gv", "g =~ Gs"))
  expect_equal(pick(covariances_of("x1")), "x1 ~~ x2")
  expect_equal(pick(c(indicators_of("g"), "g")), c("Gv", "Gs", "g"))
  # regressions
  set.seed(1)
  d <- data.frame(x1 = rnorm(50), x2 = rnorm(50), y = rnorm(50), z = rnorm(50))
  dr <- ob_path_diagram(lavaan::sem("y ~ x1 + x2\nz ~ y", data = d))
  pick_r <- function(id) path_select(dr, rlang::enquo(id), nodes = TRUE)
  expect_equal(pick_r(predictors_of("y")), c("x1", "x2"))
  expect_equal(pick_r(outcomes_of("y")), "z")
  expect_equal(pick_r(paths_to("y")), c("y ~ x1", "y ~ x2"))
  expect_equal(pick_r(paths_from("y")), "z ~ y")
  # in the functions that change diagrams
  # a latent variable's own loadings, not those onto it
  expect_equal(pick(loadings_of("Gs")), c("Gs =~ x9", "Gs =~ x8", "Gs =~ x7"))
  expect_equal(pick(paths_to("Gs")), c("g =~ Gs", "e_Gs -> Gs"))
  r <- restyle(dg, loadings_of("Gs"), color = "red")
  expect_equal(sum(r@paths@color == "red", na.rm = TRUE), 3)
  expect_equal(length(omit(dg, covariances_of("x1"))@covariances), 0)
  expect_no_error(nudge(dg, 1, 0, id = indicators_of("Gs")))
  expect_no_error(arrange_indicators(dg, factors_of("x9")))
  # errors: unknown names, bad primary, and use outside a diagram
  expect_error(restyle(dg, indicators_of("Gq"), fill = "red"), "does not have")
  expect_error(restyle(dg, loadings_of(primary = "yes"), color = "red"), "primary")
  expect_error(indicators_of("Gv"), "must be used in the")
})

test_that("variances_of(), errors_of(), and labels_of() choose variances, error nodes, and labels", {
  skip_on_cran()
  set.seed(1)
  d <- data.frame(x1 = rnorm(60), x2 = rnorm(60), x3 = rnorm(60), y = rnorm(60))
  d$y <- d$y + d$x1
  m <- "F =~ x1 + x2 + x3\ny ~ F"
  dg <- ob_path_diagram(suppressWarnings(lavaan::sem(m, data = d)))
  pick <- function(id, x = dg) path_select(x, rlang::enquo(id), nodes = TRUE)
  expect_equal(pick(variances_of("x1")), "x1 ~~ x1")
  # x1:x3 are indicators and y an outcome, so only F has no residual
  expect_equal(pick(variances_of(residual = FALSE)), "F ~~ F")
  expect_setequal(pick(variances_of(residual = TRUE)), c("x1 ~~ x1", "x2 ~~ x2", "x3 ~~ x3", "y ~~ y"))
  expect_error(restyle(dg, variances_of(residual = "yes"), color = "red"), "residual")
  # chained: the variances of F's indicators
  expect_equal(pick(indicators_of("F") |> variances_of()), c("x1 ~~ x1", "x2 ~~ x2", "x3 ~~ x3"))
  # labels of variables and of connectors
  r <- restyle(dg, indicators_of("F") |> labels_of(), color = "red")
  expect_equal(r@observed@label@color[match(c("x1", "x2", "x3", "y"), r@observed@id)], c("red", "red", "red", NA))
  r <- restyle(dg, labels_of(loadings_of("F")), color = "blue")
  expect_equal(unique(r@paths[c("F =~ x1", "F =~ x2", "F =~ x3")]@label@color), "blue")
  expect_false(identical(r@paths["y ~ F"]@label@color, "blue"))
  expect_error(restyle(dg, labels_of(), color = "red"), "names of variables or ids")
  expect_error(labels_of("F"), "must be used in the")
  # omit() removes the labels of connectors, not of variables
  expect_error(omit(dg, labels_of("F")), "labels of variables")
  # error nodes, and their residual variances
  de <- ob_path_diagram(suppressWarnings(lavaan::sem(m, data = d)), residuals = "error")
  expect_equal(pick(errors_of(), de), c("e_x1", "e_x2", "e_x3", "e_y"))
  expect_equal(pick(errors_of("y"), de), "e_y")
  expect_length(pick(errors_of("y"), dg), 0)
  r <- restyle(de, errors_of(indicators_of("F")), fill = "gray90")
  expect_equal(sum(r@errors@fill %in% "gray90"), 3)
  r <- restyle(de, labels_of(errors_of("y")), color = "red")
  expect_equal(r@error_labels["e_y"]@color, "red")
})

test_that("selectors take the node keywords in place of names", {
  skip_on_cran()
  set.seed(1)
  d <- data.frame(x1 = rnorm(60), x2 = rnorm(60), x3 = rnorm(60), y = rnorm(60))
  d$y <- d$y + d$x1
  m <- "F =~ x1 + x2 + x3\ny ~ F"
  de <- ob_path_diagram(suppressWarnings(lavaan::sem(m, data = d)), residuals = "error")
  pick <- function(id, x = de) path_select(x, rlang::enquo(id), nodes = TRUE)
  expect_equal(pick(errors_of("observed")), c("e_x1", "e_x2", "e_x3", "e_y"))
  expect_length(pick(errors_of("latent")), 0)
  expect_equal(pick(indicators_of("latent")), c("x1", "x2", "x3"))
  expect_equal(pick(errors_of("error nodes")), pick(errors_of()))
  expect_setequal(pick(paths_from("nodes")), c(pick("paths"), paste0(pick(errors_of()), " -> ", c("x1", "x2", "x3", "y"))))
  # mixed with names
  expect_equal(pick(variances_of(c("latent", "e_x1"))), c("F ~~ F", "<error label>e_x1"))
  # labels_of() takes them too: the labels of the latent variables
  r <- restyle(de, labels_of("latent"), color = "red")
  expect_equal(r@latent@label@color, "red")
  expect_equal(pick(labels_of("error nodes")), pick("error labels"))
  # ... and those of connectors, as in `id`
  labels <- c(
    paths = "path labels",
    loadings = "loading labels",
    variances = "variance labels",
    observed = "observed labels"
  )
  for (k in names(labels)) {
    expect_equal(pick(labels_of(k)), pick(labels[[k]]))
  }
  expect_length(pick(labels_of("latent variances")), 1)
  # a keyword that stands for nothing here gives nothing
  expect_length(pick(labels_of("covariances")), 0)
  expect_equal(
    restyle(de, labels_of("covariances"), color = "red"),
    restyle(de, "covariance labels", color = "red")
  )
  # keywords win over a variable with the same name
  d$observed <- d$x1
  m2 <- "F =~ observed + x2 + x3"
  d2 <- ob_path_diagram(suppressWarnings(lavaan::cfa(m2, data = d)))
  expect_equal(pick(variances_of("observed"), d2), c("observed ~~ observed", "x2 ~~ x2", "x3 ~~ x3"))
  expect_error(restyle(de, errors_of("Q"), fill = "red"), "keywords")
})

test_that("selectors take error nodes, which stand for their variables' residuals", {
  skip_on_cran()
  m <- "F =~ x1 + x2 + x3\nG =~ x4 + x5\nx1 ~~ x2\nG ~ F"
  fit <- suppressWarnings(lavaan::sem(m, data = lavaan::HolzingerSwineford1939))
  de <- ob_path_diagram(fit, residuals = "error")
  pick <- function(id) path_select(de, rlang::enquo(id), nodes = TRUE)
  pick_omit <- function(id) path_select(de, rlang::enquo(id), omitting = TRUE)
  e1 <- "<error label>e_x1"
  expect_equal(pick(labels_of("covariances")), pick("covariance labels"))
  expect_equal(
    restyle(de, labels_of("covariances"), color = "gray40"),
    restyle(de, "covariance labels", color = "gray40")
  )
  # what each selector chooses for an error node, in restyle() and omit()
  for (p in list(pick, pick_omit)) {
    expect_equal(p(variances_of(errors_of("x1"))), e1)
    expect_equal(p(labels_of(variances_of(errors_of("x1")))), e1)
    expect_equal(p(labels_of(errors_of("x1"))), e1)
    expect_length(p(variances_of(errors_of("x1"), residual = FALSE)), 0)
    expect_equal(p(variances_of(errors_of(), residual = TRUE)), paste0("<error label>", de@errors@id))
    expect_equal(p(paths_from(errors_of("x1"))), "e_x1 -> x1")
    expect_equal(p(covariances_of(errors_of("x1"))), "x1 ~~ x2")
    expect_length(p(paths_to(errors_of("x1"))), 0)
    expect_length(p(indicators_of(errors_of("x1"))), 0)
    expect_length(p(loadings_of(errors_of("x1"))), 0)
    expect_length(p(predictors_of(errors_of("G"))), 0)
  }
  expect_equal(pick(errors_of(errors_of("x1"))), "e_x1")
  # in omit(), an error node stands for its path
  expect_equal(pick_omit(errors_of("x1")), "e_x1 -> x1")
  # selectors given no variances give none (not a bare " label")
  expect_equal(pick(variances_of("F")), "F ~~ F")
  # names that are neither variables nor error nodes
  expect_error(pick(errors_of("e_x9")), "error nodes are")
  # restyle() and omit() of residual variances
  r <- restyle(de, variances_of(errors_of("x1")), color = "red")
  expect_equal(r@error_labels["e_x1"]@color, "red")
  o <- omit(de, variances_of(errors_of(c("x1", "x2"))))
  expect_equal(o@errors@id, de@errors@id)
  expect_equal(o@error_labels@id, setdiff(de@error_labels@id, c("e_x1", "e_x2")))
  expect_true(all(c("e_x1 -> x1", "e_x2 -> x2") %in% names(o@recipes)))
  # they stay removed when the diagram is redrawn
  expect_equal(nudge(o, 1, 0, id = "x1")@error_labels@id, o@error_labels@id)
  expect_null(omit(de, "error labels")@error_labels)
  expect_equal(omit(de, "e_x1 label")@error_labels@id, setdiff(de@error_labels@id, "e_x1"))
  # removing an error node removes its path and label
  o <- omit(de, errors_of("x2"))
  expect_false("e_x2" %in% o@errors@id)
  expect_false("e_x2 -> x2" %in% names(o@recipes))
  expect_false("e_x2" %in% o@error_labels@id)
  expect_equal(omit(de, paths_from(errors_of("x2")))@errors@id, o@errors@id)
  # covariances of an error node's variable
  expect_length(omit(de, covariances_of(errors_of("x1")))@covariances, 0)
})

test_that("arrange_indicators() spaces rotated nodes and slanted rows by their outlines", {
  skip_on_cran()
  fit <- lavaan::cfa("F =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  gap <- function(dg, a, b) {
    pa <- dg@observed[a]@polygon
    pb <- dg@observed[b]@polygon
    min(sqrt(outer(pa$x, pb$x, `-`)^2 + outer(pa$y, pb$y, `-`)^2))
  }
  for (w in c(270, 210, 330)) {
    dg <- ob_path_diagram(fit) |>
      restyle("observed", angle = w) |>
      arrange_indicators("F", where = w, layer_sep = 1, node_sep = 0.5)
    expect_equal(gap(dg, "x1", "x2"), 0.5, tolerance = 0.01)
    expect_equal(gap(dg, "x2", "x3"), 0.5, tolerance = 0.01)
  }
})

test_that("restyle_each() and restyle() rebuild connectors once, as step by step", {
  skip_on_cran()
  # within one call, rebuilds are noted and made once at the end
  # (path_deferred()); the diagram is the one restyling item by item gives
  dg <- ob_path_diagram(two_factor, residuals = "error")
  colors <- c(visual = "#A41E35", textual = "#2B748E")
  parts <- function(d) {
    lapply(c("paths", "variances", "covariances", "observed", "latent", "errors"), \(p) {
      o <- S7::prop(d, p)
      if (is.null(o)) NULL else o@tibble[, setdiff(names(o@tibble), c("from_label", "to_label"))]
    })
  }
  once <- restyle_each(
    dg, colors,
    c(.y, labels_of(.y), loadings_of(.y), labels_of(loadings_of(.y)), indicators_of(.y), variances_of(.y)),
    color = .x
  )
  stepwise <- dg
  for (v in names(colors)) {
    cl <- colors[[v]]
    stepwise <- stepwise |>
      restyle(v, color = cl) |>
      restyle(labels_of(v), color = cl) |>
      restyle(loadings_of(v), color = cl) |>
      restyle(labels_of(loadings_of(v)), color = cl) |>
      restyle(indicators_of(v), color = cl) |>
      restyle(variances_of(v), color = cl)
  }
  expect_equal(parts(once), parts(stepwise), tolerance = 0)
  expect_equal(once@recipes, stepwise@recipes)
  # nothing is left noted after a call, or after one that fails
  expect_null(path_defer$ids)
  expect_error(restyle_each(dg, colors, loadings_of(.y), color = .z))
  expect_null(path_defer$ids)
})

test_that("restyle_each() restyles once for each item, with .x and .y", {
  skip_on_cran()
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939
  )
  dg <- ob_path_diagram(fit)
  fc <- c(visual = "#A41E35", textual = "#2B748E")
  col_of <- \(d, ids) d@paths@color[match(ids, d@paths@id)]
  # a named vector: .x the value, .y the name
  r <- restyle_each(dg, fc, c(.y, loadings_of(.y)), color = .x)
  expect_equal(col_of(r, c("visual =~ x1", "textual =~ x6")), unname(fc))
  expect_equal(r@latent@color, unname(fc))
  # without id, the item's name is the part
  r <- restyle_each(dg, fc, fill = .x)
  expect_equal(r@latent@fill, unname(fc))
  # a class_color with ids
  r <- restyle_each(dg, class_color(fc), loadings_of(.y), color = .x)
  expect_equal(col_of(r, c("visual =~ x2", "textual =~ x5")), unname(fc))
  # an ob_style with ids: each property only on the parts that take it
  st <- ob_style(id = names(fc), color = unname(fc), fill = c("gray90", "gray80"))
  r <- restyle_each(dg, st, c(.y, indicators_of(.y), loadings_of(.y)))
  expect_equal(r@latent@fill, c("gray90", "gray80"))
  expect_equal(r@observed@fill, rep(c("gray90", "gray80"), each = 3))
  expect_equal(col_of(r, c("visual =~ x3", "textual =~ x4")), unname(fc))
  # settings override the style
  r <- restyle_each(dg, st, loadings_of(.y), color = "black")
  expect_equal(unique(r@paths@color), "black")
  # parts of the diagram: .x is the node, as it is at this step
  r0 <- restyle_each(dg, fc, color = .x)
  r <- restyle_each(r0, "latent", labels_of(loadings_of(.x)), color = .x@color)
  expect_equal(
    r@paths[c("visual =~ x1", "textual =~ x4")]@label@color,
    unname(fc)
  )
  # connectors: .from and .to are the nodes each joins
  r <- restyle_each(r0, "covariances", gradient = c(.from@color, .to@color))
  expect_equal(r@covariances@gradient[[1]], unname(fc))
  r <- restyle_each(r0, "loadings", color = .from@color)
  expect_equal(col_of(r, c("visual =~ x1", "textual =~ x6")), unname(fc))
  r <- restyle_each(r0, "latent variances", color = .to@color)
  expect_equal(r@variances@color[match(c("visual ~~ visual", "textual ~~ textual"), r@variances@id)], unname(fc))
  # nodes have no ends
  r <- restyle_each(dg, "latent", fill = if (is.null(.from)) "gray" else "red")
  expect_equal(unique(r@latent@fill), "gray")
  de <- ob_path_diagram(fit, residuals = "error")
  r <- restyle_each(de, "error paths", color = if (startsWith(.from@id, "e_")) "red" else "black")
  expect_equal(unique(r@paths[startsWith(r@paths@id, "e_")]@color), "red")
  # labels_of() takes a node too
  r <- restyle_each(dg, "latent", labels_of(.x), color = "red")
  expect_equal(r@latent@label@color, c("red", "red"))
  # errors
  expect_error(restyle_each(dg, c(1, 2), color = "red"), "must be given")
  expect_error(restyle_each(dg, "latent labels", color = "red"), "not labels")
  expect_error(restyle_each(dg, fc, .y, "red"), "must be named")
  expect_error(restyle_each("a", fc, color = .x), "must be a diagram")
})


test_that("error nodes are error_sep (or error_spacing) from their variables, and restyle() sets each one's side and distance", {
  skip_on_cran()
  m <- "F =~ x1 + x2 + x3\nG =~ x4 + x5\nG ~ F"
  fit <- suppressWarnings(lavaan::sem(m, data = lavaan::HolzingerSwineford1939))
  node <- function(d, v) if (v %in% d@observed@id) d@observed[v] else d@latent[v]
  dist <- function(d, v) distance(d@errors[paste0("e_", v)]@center, node(d, v)@center)
  side <- function(d, v) {
    e <- d@errors[paste0("e_", v)]@center
    n <- node(d, v)@center
    round((atan2(e@y - n@y, e@x - n@x) * 180 / pi) %% 360)
  }
  de <- ob_path_diagram(fit, residuals = "error")
  # edge to edge: 0.75, with an error radius of 0.5 and a square of half
  # height 1
  expect_equal(dist(de, "x1"), 2.25)
  d2 <- ob_path_diagram(fit, residuals = "error", error_sep = 1.5)
  expect_equal(dist(d2, "x1"), 3)
  expect_equal(dist(d2, "G") - dist(de, "G"), 0.75)
  d3 <- ob_path_diagram(fit, residuals = "error", error_spacing = 3)
  expect_equal(c(dist(d3, "x1"), dist(d3, "G")), c(3, 3))
  expect_error(ob_path_diagram(fit, residuals = "error", error_sep = 1, error_spacing = 3), "not both")
  expect_error(ob_path_diagram(fit, residuals = "error", error_sep = -1), "error_sep")
  # one error node's distance, between edges or centers
  r <- restyle(de, "e_x1", sep = 2)
  expect_equal(dist(r, "x1"), 3.5)
  expect_equal(dist(r, "x2"), 2.25)
  r <- restyle(de, "e_x1", spacing = 4)
  expect_equal(dist(r, "x1"), 4)
  expect_equal(dist(restyle(r, "e_x1", sep = 1), "x1"), 2.5)
  expect_error(restyle(de, "e_x1", sep = 1, spacing = 3), "not both")
  # and its side, kept when variables move
  r <- restyle(de, "e_x1", where = "left", spacing = 3)
  expect_equal(side(r, "x1"), 180)
  m1 <- nudge(r, 0.5, 0.2, id = "x1")
  expect_equal(c(side(m1, "x1"), dist(m1, "x1")), c(180, 3))
  m2 <- place(r, "G", from = "F", where = "right", sep = 4)
  expect_equal(c(side(m2, "x1"), dist(m2, "x1")), c(180, 3))
  # the residual variance moves with it
  lab <- r@error_labels["e_x1"]@center
  expect_lt(lab@x, r@errors["e_x1"]@center@x)
  # one value for each, or one for all, with other settings
  r <- restyle(de, c("e_x1", "e_x3"), where = c("left", "right"), sep = c(0.5, 1))
  expect_equal(c(side(r, "x1"), side(r, "x3")), c(180, 0))
  expect_equal(c(dist(r, "x1"), dist(r, "x3")), c(2, 2.5))
  r <- restyle(de, "error nodes", where = degree(225), fill = "gray90")
  expect_equal(vapply(c("x1", "x4", "G"), \(v) side(r, v), numeric(1), USE.NAMES = FALSE), rep(225, 3))
  expect_equal(unique(r@errors@fill), "gray90")
  r <- restyle_each(de, c(e_x1 = "left", e_x3 = "right"), where = .x)
  expect_equal(c(side(r, "x1"), side(r, "x3")), c(180, 0))
  # NA returns it to the outer side
  r <- restyle(restyle(de, "e_x1", where = "left"), "e_x1", where = NA)
  expect_equal(side(r, "x1"), side(de, "x1"))
  # only error nodes take them
  expect_error(restyle(de, "x1", sep = 2), "only on error nodes")
  expect_error(restyle(de, "e_x1", where = "nowhere"), "named directions")
  expect_error(restyle(de, c("e_x1", "e_x2", "e_x3"), sep = c(1, 2)), "length 1")
})

test_that("unstandardized estimates have a true minus sign", {
  pt <- data.frame(
    lhs = "y", op = "~", rhs = c("a", "b", "c"),
    est = c(-1, -0.5, 0.25), free = c(1, 0, 1)
  )
  expect_identical(
    unname(path_estimate_labels(pt, "est", signif = FALSE)),
    c("\u22121.00", "\u22120.5", "0.25")
  )
})

test_that("restyle_each() and styles work when some paths are arcs", {
  skip_on_cran()
  dg <- ob_path_diagram("x4 ~ .4*x1 + .1*x2\nx7 ~ .2*x4 + -.1*x2")
  expect_s7_class(dg@paths, ob_shape_list)
  each <- restyle_each(dg, "paths", color = "red")
  styled <- restyle(dg, "paths", style = ob_style(color = "red"))
  for (d in list(each, styled)) {
    colors <- unlist(lapply(part_objects(d@paths), \(o) o@color))
    expect_true(all(colors == "red"))
  }
})

test_that("labels of crossing regressions slide clear of each other", {
  skip_on_cran()
  path_of <- \(d, id) unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == id)]]
  model <- "
    a2 ~ .4*a1 + .2*b1
    b2 ~ .1*a1 + .5*b1
    a1 ~~ .3*b1"
  dg <- ob_path_diagram(model, direction = "right")
  at <- \(d, id) path_of(d, id)@label@position
  center <- \(d, id) {
    p <- path_of(d, id)@label@center
    c(p@x, p@y)
  }
  # the two that would meet in the middle do not
  crossing <- c("b2 ~ a1", "a2 ~ b1")
  expect_true(all(vapply(crossing, \(id) at(dg, id), 0) %in% c(NA, 0.5) == FALSE))
  apart <- abs(center(dg, crossing[1]) - center(dg, crossing[2]))
  size <- unlist(label_size_estimate(".2", em = path_em(dg@layout)))
  expect_true(any(apart > size))
  # the ones that nothing crosses stay in the middle
  expect_true(is.na(at(dg, "a2 ~ a1")))
  expect_true(is.na(at(dg, "b2 ~ b1")))
  # each label is on its path, and stays there when it is drawn again
  again <- path_rebuild(dg, names(dg@recipes))
  for (id in crossing) {
    p <- path_of(dg, id)@midpoint(at(dg, id))
    expect_equal(center(dg, id), c(p@x, p@y))
    expect_equal(center(again, id), center(dg, id))
  }
  # positions and alignments given by hand win, also when nodes move
  fixed <- restyle(dg, "regression labels", position = 0.5) |>
    place("b2", from = "a2", where = "below", sep = 3)
  expect_equal(at(fixed, "b2 ~ a1"), 0.5)
  lined <- align_labels(dg, "regressions", position = 0.3)
  moved <- place(lined, "b2", from = "a2", where = "below", sep = 3)
  expect_equal(path_slide_labels(moved), moved)
})

test_that("labels slide when nodes move, and paths keep their changes", {
  skip_on_cran()
  path_of <- \(d, id) unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == id)]]
  model <- "
    a2 ~ .4*a1 + .2*b1
    b2 ~ .1*a1 + .5*b1"
  dg <- ob_path_diagram(model, direction = "right")
  dg@paths@color <- "red"
  # with b2 above a2, the paths that crossed do not, and the others do
  dg <- place(dg, "b2", from = "a2", where = "above", sep = 1)
  at <- \(id) path_of(dg, id)@label@position
  expect_true(is.na(at("b2 ~ a1")))
  expect_false(is.na(at("a2 ~ a1")) && is.na(at("b2 ~ b1")))
  # a1's path to a2 is not drawn again, but its label may slide
  expect_equal(path_of(dg, "a2 ~ a1")@color, "red")
})

test_that("a label goes back when what it slid away from is gone", {
  skip_on_cran()
  path_of <- \(d, id) unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == id)]]
  at <- \(d, id) path_of(d, id)@label@position
  dg <- ob_path_diagram("
    a2 ~ .4*a1 + .2*b1
    b2 ~ .1*a1 + .5*b1", direction = "right")
  expect_false(is.na(at(dg, "b2 ~ a1")))
  expect_true(is.na(at(omit(dg, "a2 ~ b1"), "b2 ~ a1")))
  # a loop that restyle() moves out of the way
  up <- ob_path_diagram("y ~ .5*x\ny ~~ .7*y", direction = "right") |>
    place("x", from = "y", where = "above", sep = 3) |>
    restyle("y ~~ y", where = "above")
  expect_false(is.na(at(up, "y ~ x")))
  expect_true(is.na(at(restyle(up, "y ~~ y", where = "right"), "y ~ x")))
})

test_that("a label does not slide onto an arrowhead", {
  line <- cbind(c(0, 4), c(0, 0))
  # lines cross all of it but its end
  others <- lapply(seq(0.4, 3, by = 0.2), \(x) cbind(c(x, x), c(-1, 1)))
  lines <- c(list(line), others)
  n <- length(lines)
  size <- rbind(c(0.5, 0.4), matrix(0, n - 1, 2))
  center <- rbind(c(2, 0), matrix(NA_real_, n - 1, 2))
  boxes <- data.frame(box_x = 0, box_y = 9, width = 1, height = 1)
  slide <- \(head) slide_labels(lines, size, boxes, rep(0.5, n), 1L, center, head)[1]
  expect_equal(slide(0), 0.85)
  expect_lt(slide(0.6), 0.85)
})

test_that("variances have one size and shape", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  m <- "F =~ .7*x1 + .8*x2 + .6*x3\nx1 ~~ .2*x2"
  widths <- function(dg) {
    o <- part_objects(dg@variances)
    out <- vapply(o, \(v) (v@p[[1]][1] - v@p[[1]][5])@r, numeric(1))
    stats::setNames(out, vapply(o, \(v) v@id, character(1)))
  }
  one <- \(w) rep(unname(w[1]), length(w))
  dg <- ob_path_diagram(m)
  w <- widths(dg)
  expect_length(w, 4)
  expect_equal(unname(w), one(w), tolerance = 1e-6)
  shape <- \(v) c(stats::dist(cbind(v@p[[1]]@x, v@p[[1]]@y)))
  expect_equal(shape(dg@variances["F ~~ F"]), shape(dg@variances["x1 ~~ x1"]), tolerance = 1e-5)

  # one small node does not make the others tiny, unless it would not fit
  expect_equal(widths(restyle(dg, "x1", a = 0.9, b = 0.9)), w, tolerance = 1e-5)
  tiny <- widths(restyle(dg, "x1", a = 0.4, b = 0.4))
  expect_lt(tiny[[1]], w[[1]])
  expect_equal(unname(tiny), one(tiny), tolerance = 1e-5)
  # and they return to their size when it is omitted
  expect_equal(unname(widths(omit(restyle(dg, "x1", a = 0.4, b = 0.4), "x1 ~~ x1"))), unname(w[1:3]), tolerance = 1e-5)
  # larger nodes have larger variances
  expect_gt(widths(ob_path_diagram(m, observed = redefault(ob_observed, a = 1.3, b = 1.3)))[[1]], w[[1]])

  # moving a variable keeps the size
  expect_equal(widths(nudge(dg, 1, 0, id = "x3")), w, tolerance = 1e-5)
  # a theta or width that is given wins, and the others keep their size
  own <- widths(restyle(dg, "F ~~ F", width = 1.5))
  expect_equal(own[["F ~~ F"]], 1.5)
  expect_equal(own[names(own) != "F ~~ F"], w[names(w) != "F ~~ F"], tolerance = 1e-5)
  expect_gt(widths(restyle(dg, "F ~~ F", theta = 80))[["F ~~ F"]], 1.5)
  expect_equal(unname(widths(ob_path_diagram(m, variance = redefault(ob_variance, width = 1)))), rep(1, 4))
  # a maker's theta, or a maker with no width, sizes each from its node
  by_node <- widths(ob_path_diagram(m, variance = redefault(ob_variance, theta = 50.001)))
  expect_gt(by_node[["F ~~ F"]], by_node[["x1 ~~ x1"]] + 0.2)
  plain <- widths(ob_path_diagram(m, variance = \(...) ob_variance(...)))
  expect_equal(plain, by_node, tolerance = 1e-3)
})

test_that("variances that syntax does not write have no label", {
  skip_on_cran()
  text <- function(dg, id) dg@recipes[[id]]$args$label
  dg <- ob_path_diagram("y ~ .5*x\ny ~~ .6*y")
  expect_equal(text(dg, "y ~~ y"), ".60")
  expect_equal(text(dg, "x ~~ x"), "")
  # one written as 0 is 0
  expect_equal(text(ob_path_diagram("y ~ .5*x\nx ~~ 1*x\ny ~~ 0*y"), "y ~~ y"), "0")
  # with none written, the model is completed
  expect_equal(text(ob_path_diagram("y ~ .5*x"), "y ~~ y"), ".75")
})

test_that("the direction of a layout is that of its layers", {
  skip_on_cran()
  lay <- tibble::tibble(
    id = letters[1:5],
    rank = c(1, 1, 2, 2, 2),
    x = c(10, 12, -9, -6, -3),
    y = c(0, 0, 5, 5, 5)
  )
  expect_equal(path_direction(lay), "up")
  expect_equal(path_direction(transform(lay, y = -y)), "down")
  expect_equal(path_direction(transform(lay, x = y, y = x)), "right")
  expect_equal(path_direction(transform(lay, x = -y, y = x)), "left")
  # one variable in each layer
  expect_equal(path_direction(lay[c(1, 3), ]), "left")

  # a growth model whose covariates start far to the left of the waves
  dg <- ob_path_diagram("
    i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4
    s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4
    i ~ x1
    s ~ x1
    t1 ~ c1
    t2 ~ c2
  ")
  expect_equal(dg@direction, "up")
  expect_equal(dg@outward[["t1"]], 270)
})

test_that("names too wide for their nodes are wrapped", {
  wrap <- \(x) path_wrap_names(x, width = 2, em = 0.4)
  expect_equal(
    wrap(c("parental_education", "Visual Perception", "readingSpeed", "WISC.V.Matrix.Reasoning")),
    c("parental<br>education", "Visual<br>Perception", "reading<br>Speed", "WISC.V.<br>Matrix.<br>Reasoning")
  )
  # lines are about as wide as one another, not filled from the first
  expect_equal(path_wrap_names("a_bb_cc_dd_ee", 2.2, 0.4), "a_bb_cc<br>dd_ee")
  # only underscores where a line ends are left out
  expect_equal(wrap("academic_self-efficacy_"), "academic<br>self-<br>efficacy_")
  expect_equal(wrap("_hidden__variable"), "_hidden<br>variable")
  # short names, single words, and labels with their own lines are kept
  kept <- c("x_1", "mathematics", "IQ", "one<br>line_that_is_long", "", NA)
  expect_equal(wrap(kept), kept)
  expect_equal(wrap(character(0)), character(0))

  m <- "
    SES =~ .7*parental_education + .7*household_income + .7*occupational_prestige
    Achievement =~ .7*reading_fluency + .7*math + .7*science_knowledge
    Achievement ~ .5*SES
  "
  dg <- ob_path_diagram(m)
  expect_equal(dg@observed["parental_education"]@label@label, "parental<br>education")
  expect_equal(dg@observed["math"]@label@label, "math")
  # ids are the names in the model
  expect_true("SES =~ parental_education" %in% names(dg@recipes))
  # labels that are given are wrapped, too
  dg <- ob_path_diagram(m, labels = c(math = "Mathematics Achievement"))
  expect_equal(dg@observed["math"]@label@label, "Mathematics<br>Achievement")
  skip_on_cran()
  # (the text is measured with the system's font, which is wider on Linux)
  skip_on_os(c("mac", "linux", "solaris"))
  problems <- check_diagram(ggdiagram(font_size = 11) + ob_path_diagram(m), 7, 5.6)
  expect_equal(nrow(problems), 0)
})

test_that("neighbors in a row have room for a path between them", {
  skip_on_cran()
  gap <- function(dg, a, b) {
    box <- \(v) (if (v %in% dg@latent@id) dg@latent[v] else dg@observed[v])@bounding_box
    box(b)@west@x - box(a)@east@x
  }
  m <- "F =~ y1 + y2 + y3 + y4\nm ~ x\nF ~ m"
  dg <- ob_path_diagram(m)
  expect_gte(gap(dg, "x", "m"), 1.89)
  expect_gte(gap(dg, "m", "F"), 1.89)

  # the latent variables stay over their indicators
  dg <- ob_path_diagram("X =~ a + b + c\nY =~ d + e + f\nY ~ X\nz ~ Y")
  x <- \(v) dg@layout$x[match(v, dg@layout$id)]
  expect_equal(x(c("X", "Y")), x(c("b", "e")))
  expect_gte(gap(dg, "Y", "z"), 1.89)
  # with two indicators each, too
  dg <- ob_path_diagram("X =~ a + b\nY =~ d + e\nY ~ X")
  centers <- c(mean(x(c("a", "b"))), mean(x(c("d", "e"))))
  expect_equal(x(c("X", "Y")), centers)
})

test_that("observed causes of latent variables have a layer of their own", {
  skip_on_cran()
  place_of <- \(dg, v, column) dg@layout[[column]][match(v, dg@layout$id)]
  dg <- ob_path_diagram("F =~ y1 + y2 + y3\nF ~ x1 + x2 + x3")
  expect_equal(place_of(dg, c("y1", "F", "x1", "x3"), "rank"), c(1, 2, 3, 3))
  # centered over what they cause
  expect_equal(mean(place_of(dg, c("x1", "x2", "x3"), "x")), place_of(dg, "F", "x"))
  # causes on the left, and indicators on the right
  dg <- ob_path_diagram("F =~ y1 + y2 + y3\nF ~ x1 + x2 + x3", direction = "left")
  expect_true(all(diff(place_of(dg, c("x1", "F", "y1"), "x")) > 0))

  # in the order of their outcomes, so that paths do not cross
  dg <- ob_path_diagram("X =~ a1 + a2 + a3\nY =~ b1 + b2 + b3\nY ~ X + z + w\nX ~ w", columns = FALSE)
  expect_lt(place_of(dg, "w", "x"), place_of(dg, "z", "x"))
  expect_equal(place_of(dg, "z", "x"), place_of(dg, "Y", "x"))

  # in the row of the latent variables if one predicts an observed variable,
  # or if a higher-order latent variable would be in the way
  dg <- ob_path_diagram("F =~ y1 + y2 + y3\nm ~ x\nF ~ m + x")
  expect_equal(place_of(dg, c("x", "m", "F"), "rank"), c(2, 2, 2))
  higher <- "a =~ a1 + a2\nb =~ b1 + b2\ng =~ a + b"
  expect_equal(place_of(ob_path_diagram(paste0(higher, "\na ~ x")), "x", "rank"), 2)
  expect_equal(place_of(ob_path_diagram(paste0(higher, "\ng ~ x")), "x", "rank"), 4)
})

test_that("the general factor of a bifactor model is across from the group factors", {
  skip_on_cran()
  m <- "g =~ .3*x1 + .7*x2 + .6*x3 + .7*x4 + .2*x5 + .7*x6
    s =~ .6*x1 + .3*x2 + .5*x3
    t =~ .4*x4 + .7*x5 + .2*x6"
  at <- \(dg, v, column) dg@layout[[column]][match(v, dg@layout$id)]
  dg <- ob_path_diagram(m)
  expect_equal(at(dg, c("g", "x1", "s", "t"), "rank"), c(0, 1, 2, 2))
  expect_lt(at(dg, "g", "y"), at(dg, "x1", "y"))
  expect_gt(at(dg, "s", "y"), at(dg, "x1", "y"))
  # indicators in order, whatever they load on most
  expect_equal(dg@layout$id[dg@layout$rank == 1], paste0("x", 1:6))
  expect_equal(at(dg, "g", "x"), mean(at(dg, paste0("x", 1:6), "x")))
  expect_equal(at(dg, "s", "x"), at(dg, "x2", "x"))
  top <- ob_path_diagram(m, direction = "down")
  expect_gt(at(top, "g", "y"), at(top, "x1", "y"))

  # variances are turned away from the general factor, and its loadings end on
  # the other side of the middle
  expect_lt(dg@outward[["x1"]], 270)
  expect_gt(dg@outward[["x6"]], 270)
  end <- \(dg, id) dg@paths[id]@p2@x
  expect_gt(end(dg, "g =~ x1"), at(dg, "x1", "x"))
  expect_lt(end(dg, "g =~ x6"), at(dg, "x6", "x"))

  # covariances fixed at 0 are not drawn; others are
  zero <- ob_path_diagram(paste0(m, "\ng ~~ 0*s + 0*t\ns ~~ 0*t\nx1 ~~ .2*x2"))
  expect_equal(at(zero, "g", "rank"), 0)
  expect_equal(zero@covariances@id, "x1 ~~ x2")

  # an indicator of the general factor alone is with the others
  only <- ob_path_diagram("g =~ a + x1 + x2 + x3 + x4\ns =~ x1 + x2\nt =~ x3 + x4")
  expect_equal(at(only, c("a", "x1"), "rank"), c(1, 1))

  # residuals of each kind, intercepts, and columns
  for (r in c("variance", "error", "none", "lisrel")) {
    expect_no_error(ob_path_diagram(m, residuals = r))
  }
  expect_no_error(ob_path_diagram(paste0(m, "\nx1 + x4 ~ .5*1"), direction = "right"))
})

test_that("a general factor needs group factors, and no other relationships", {
  general <- \(m) path_general_factor(path_partable(m))
  m <- "g =~ x1 + x2 + x3 + x4\ns =~ x1 + x2\nt =~ x3 + x4"
  expect_equal(general(m), "g")
  expect_equal(general(paste0(m, "\ns ~ age")), "g")
  # its path would cross the indicators
  expect_null(general(paste0(m, "\ny ~ g")))
  expect_null(general(paste0(m, "\ng ~~ s")))
  # one other factor (e.g., an intercept and slope)
  expect_null(general("i =~ t1 + t2 + t3\ns =~ t1 + t2 + t3"))
  expect_null(general("i =~ t1 + t2 + t3\ns =~ t1 + t2 + t3\nq =~ t1 + t2 + t3"))
  # not all the indicators
  expect_null(general("g =~ x1 + x2 + x3\ns =~ x1 + x2\nt =~ x3 + x4"))
  # a higher-order factor
  expect_null(general("s =~ x1 + x2\nt =~ x3 + x4\ng =~ s + t"))
})

test_that("two mediators in a series are raised, so that every path is straight", {
  skip_on_cran()
  m <- "m1 ~ .5*x\nm2 ~ .4*m1 + .2*x\ny ~ .4*m2 + .2*x + .2*m1"
  at <- \(dg, column) stats::setNames(dg@layout[[column]], dg@layout$id)
  regressions <- \(dg) dg@recipes[vapply(dg@recipes, \(r) r$role == "regression", logical(1))]
  dg <- ob_path_diagram(m)
  y <- at(dg, "y")
  expect_equal(y[["x"]], y[["y"]])
  expect_equal(y[["m1"]], y[["m2"]])
  expect_gt(y[["m1"]], y[["x"]] + 2)
  expect_equal(names(sort(at(dg, "x"))), c("x", "m1", "m2", "y"))
  for (r in regressions(dg)) expect_null(path_bend(dg, r))
  # variances away from the paths
  expect_equal(unlist(dg@outward[c("m1", "m2")], use.names = FALSE), c(90, 90))
  # in a column, to the left
  up <- ob_path_diagram(m, direction = "up")
  expect_lt(at(up, "x")[["m1"]], at(up, "x")[["x"]])
  # tall boxes are cleared, too
  tall <- ob_path_diagram(m, observed = redefault(ob_rectangle, width = 2, height = 4))
  for (r in regressions(tall)) expect_null(path_bend(tall, r))
  # a chain with no path that skips a variable is a line
  expect_length(unique(at(ob_path_diagram("m1 ~ x\nm2 ~ m1\ny ~ m2"), "y")), 1)
  # so is one with a single mediator, or three
  expect_length(unique(at(ob_path_diagram("m ~ x\ny ~ m + x"), "y")), 1)
  expect_length(unique(at(ob_path_diagram("m1 ~ x\nm2 ~ m1\nm3 ~ m2\ny ~ m3 + x"), "y")), 1)
})

test_that("of paths that curve over variables in a line, longer ones rise higher", {
  skip_on_cran()
  # the height of each arc, about its bend times half its length
  height <- function(dg, id) {
    r <- dg@recipes[[id]]
    k <- match(r$vars, dg@layout$id)
    abs(path_bend(dg, r)) * sqrt(diff(dg@layout$x[k])^2 + diff(dg@layout$y[k])^2) / 2
  }
  dg <- ob_path_diagram("m1 ~ x\nm2 ~ m1 + x\nm3 ~ m2 + m1 + x\ny ~ m3 + m2 + m1 + x")
  expect_gt(height(dg, "m3 ~ x"), height(dg, "m2 ~ x") + 1)
  expect_gt(height(dg, "y ~ x"), height(dg, "m3 ~ x") + 1)
  # those that end at the same variable arrive at different angles
  bend <- \(id) abs(path_bend(dg, dg@recipes[[id]]))
  expect_gte(bend("y ~ x"), bend("y ~ m1") + path_over_apart - 1e-9)
  expect_gte(bend("y ~ m1"), bend("y ~ m2") + path_over_apart - 1e-9)
  # paths of the same length, when variables are at the same place
  same <- place(dg, "m1", from = "x", where = "right", sep = -2)
  expect_equal(same@layout$x[same@layout$id == "m1"], same@layout$x[same@layout$id == "x"])
  expect_equal(abs(path_bend(same, same@recipes[["y ~ x"]])), abs(path_bend(same, same@recipes[["y ~ m1"]])))
  # latent variables in a row
  sem <- ob_path_diagram("X =~ a + b\nM =~ c + d\nN =~ e + f\nY =~ g + h\nM ~ X\nN ~ M + X\nY ~ N + X")
  expect_gt(height(sem, "Y ~ X"), height(sem, "N ~ X") + 1)
})

test_that("growth factors are in order of the power of time, and waves in order", {
  row <- \(m, r = 2) {
    l <- ob_path_diagram(m)@layout
    l$id[l$rank == r]
  }
  i <- "i =~ 1*t1 + 1*t2 + 1*t3 + 1*t4\n"
  s <- "s =~ 0*t1 + 1*t2 + 2*t3 + 3*t4\n"
  q <- "q =~ 0*t1 + 1*t2 + 4*t3 + 9*t4\n"
  k <- "k =~ 0*t1 + 1*t2 + 8*t3 + 27*t4\n"
  waves <- paste0("t", 1:4)
  expect_equal(row(paste0(i, s, q)), c("i", "s", "q"))
  # whatever their order in the syntax
  expect_equal(row(paste0(q, s, i)), c("i", "s", "q"))
  expect_equal(row(paste0(q, s, i), 1), waves)
  expect_equal(row(paste0(k, q, i, s)), c("i", "s", "q", "k"))
  expect_equal(row(paste0(s, i), 1), waves)
  # time centered, and orthogonal contrasts
  centered <- paste0("q =~ 9*t1 + 1*t2 + 1*t3 + 9*t4\ns =~ -3*t1 + -1*t2 + 1*t3 + 3*t4\n", i)
  expect_equal(row(centered), c("i", "s", "q"))
  expect_equal(row(centered, 1), waves)
  contrasts <- "i =~ 1*t1 + 1*t2 + 1*t3\nq =~ 1*t1 + -2*t2 + 1*t3\ns =~ -1*t1 + 0*t2 + 1*t3"
  expect_equal(row(contrasts), c("i", "s", "q"))
  # loadings that are estimated, and piecewise growth, as written
  expect_equal(row(paste0("s =~ 0*t1 + 1*t2 + t3 + t4\n", i)), c("i", "s"))
  piecewise <- paste0("s1 =~ 0*t1 + 1*t2 + 1*t3 + 1*t4\ns2 =~ 0*t1 + 0*t2 + 1*t3 + 2*t4\n", i)
  expect_equal(row(piecewise), c("i", "s1", "s2"))
  # a predictor is before its outcome
  expect_equal(row(paste0(i, s, "i ~ s")), c("s", "i"))
  # each process has its own
  other <- gsub("t([1-4])", "u\\1", paste0("b", substring(s, 2), "a", substring(i, 2)))
  expect_equal(row(paste0(i, s, other)), c("i", "s", "a", "b"))
  # centered over the waves
  l <- ob_path_diagram(paste0(i, s, q))@layout
  expect_equal(l$x[l$id == "s"], mean(l$x[l$rank == 1]))

  # a fit in which the acceleration has no variance
  skip_if_not_installed("lavaan")
  skip_on_cran()
  fit <- suppressWarnings(lavaan::growth(
    paste0(i, s, q, "q ~~ 0*q + 0*i + 0*s"),
    data = lavaan::Demo.growth
  ))
  expect_equal(row(fit), c("i", "s", "q"))

  # factors that share their indicators, but are not growth factors
  growth <- \(m) path_growth_factors(path_partable(m))
  expect_length(growth("A =~ .7*a + .6*b + .1*c\nB =~ .1*a + .2*b + .8*c"), 0)
  expect_length(growth("A =~ a + b + c\nB =~ a + b + c"), 0)
  expect_length(growth("A =~ .5*a + .5*b\nB =~ .5*c + .5*d"), 0)
})

test_that("growth factors are as far apart as the waves, with loadings on one line", {
  skip_on_cran()
  syntax <- function(waves, power) {
    f <- c("i", "s", "q")
    paste(vapply(0:power, \(p) {
      paste(f[p + 1], "=~", paste0((seq_len(waves) - 1)^p, "*t", seq_len(waves), collapse = " + "))
    }, character(1)), collapse = "\n")
  }
  centers <- \(dg, on = "x") stats::setNames(dg@layout[[on]], dg@layout$id)
  label_at <- function(dg, on = "y", id = "loading") {
    keep <- names(Filter(\(r) r$role == id, dg@recipes))
    paths <- Filter(\(o) o@id %in% keep, part_objects(dg@paths))
    vapply(paths, \(o) S7::prop(o@label@center, on), numeric(1))
  }
  for (power in 1:2) {
    dg <- ob_path_diagram(paste0(syntax(5, power), "\ni ~~ .3*s"))
    x <- centers(dg)
    factors <- c("i", "s", "q")[0:power + 1]
    step <- x[["t2"]] - x[["t1"]]
    expect_equal(unname(diff(x[factors])), rep(step, power))
    expect_equal(mean(x[factors]), x[["t3"]])
    # one line, evenly spaced
    expect_length(unique(round(label_at(dg), 6)), 1)
    at <- sort(label_at(dg, "x"))
    expect_equal(unname(diff(at)), rep(step / (power + 2), length(at) - 1), tolerance = 1e-5)
    # above the arrowheads
    expect_gt(label_at(dg)[1], centers(dg, "y")[["t1"]] + path_observed_half + path_growth_clear)
    # the area of the waves
    expect_equal(dg@latent["i"]@radius, 2 / sqrt(pi))
  }
  # the line stays when the diagram changes
  moved <- place(dg, "i", from = "s", where = "left", sep = 2)
  expect_length(unique(round(label_at(moved), 6)), 1)
  styled <- restyle(dg, "s =~ t2", color = "red")
  expect_equal(label_at(styled), label_at(dg))
  # and can be given up
  expect_gt(length(unique(round(label_at(align_labels(dg, "loadings", position = NULL)), 3))), 1)

  # in columns
  side <- ob_path_diagram(syntax(4, 2), direction = "right")
  y <- centers(side, "y")
  expect_equal(y[["i"]] - y[["s"]], y[["t1"]] - y[["t2"]])
  expect_length(unique(round(label_at(side, "x"), 6)), 1)

  # distances, nodes, and labels as given
  own <- ob_path_diagram(syntax(5, 2), node_sep = 0.4)
  expect_equal(unname(diff(centers(own)[c("t1", "t2")])), 2.4)
  expect_equal(own@latent["i"]@radius, path_latent_half)
  big <- ob_path_diagram(syntax(4, 1), latent = redefault(ob_latent, radius = 2))
  expect_equal(big@latent["i"]@radius, 2)
  expect_gt(diff(centers(big)[c("i", "s")]), 4)
  # names that need larger circles, other latent variables, and many waves
  long <- ob_path_diagram(syntax(4, 2), labels = c(q = "Acceleration"))
  expect_equal(long@latent["i"]@radius, path_latent_half)
  mixed <- ob_path_diagram(paste0(syntax(4, 1), "\nf =~ .7*a + .6*b + .8*c"))
  expect_equal(mixed@latent["i"]@radius, path_latent_half)
  expect_equal(diff(centers(mixed)[c("i", "s")]), diff(centers(mixed)[c("t1", "t2")]), ignore_attr = TRUE)
  many <- ob_path_diagram(syntax(8, 1))
  expect_gt(diff(centers(many)[c("i", "s")]), 2 * diff(centers(many)[c("t1", "t2")]))
})

test_that("the loadings of a wide row of indicators have room for their labels", {
  skip_on_cran()
  model <- \(f, k = 3) paste(vapply(seq_len(f), \(j) {
    paste0("F", j, " =~ ", paste0(".7*x", (j - 1) * k + seq_len(k), collapse = " + "))
  }, character(1)), collapse = "\n")
  gap <- \(d, on = "y") {
    z <- d@layout[[on]]
    abs(z[d@layout$id == "F1"] - z[d@layout$id == "x1"])
  }
  usual <- 2.55 + path_observed_half + path_latent_half
  # a row that does not make the diagram smaller is as it was
  expect_equal(gap(ob_path_diagram(model(2))), usual)
  expect_equal(gap(ob_path_diagram(model(3))), usual)
  # the wider the row, the longer the loadings
  five <- ob_path_diagram(model(5))
  expect_gt(gap(ob_path_diagram(model(4))), usual + 0.5)
  expect_gt(gap(five), gap(ob_path_diagram(model(4))) + 0.5)
  # (where fonts are wide, as on Linux, neighboring labels can touch)
  found <- check_diagram(ggdiagram() + five, width = 7, height = 5)
  expect_setequal(setdiff(found$problem, "text_on_text"), character(0))
  # in columns
  expect_gt(gap(ob_path_diagram(model(5), direction = "right"), "x"), usual + 1)
  # a distance that is given is kept
  expect_equal(gap(ob_path_diagram(model(5), layer_sep = 2.55)), usual)
  expect_equal(gap(ob_path_diagram(model(5), layer_spacing = 5)), 5)
  old <- options(ggdiagram.layer_sep = 2)
  on.exit(options(old))
  expect_equal(gap(ob_path_diagram(model(5))), usual - 0.55)
  options(old)
  # only the row of indicators
  high <- ob_path_diagram(paste0(model(4), "\nA =~ .7*F1 + .7*F2\nB =~ .7*F3 + .7*F4"))
  y <- sort(unique(round(high@layout$y, 6)))
  expect_gt(y[2] - y[1], usual + 0.5)
  expect_equal(y[3] - y[2], 2.55 + 2 * path_latent_half, tolerance = 1e-6)
})

test_that("direct paths have room to pass between mediators", {
  skip_on_cran()
  model <- "M1 ~ .4*A + .3*B\nM2 ~ .2*A + .5*B\nY ~ .3*M1 + .4*M2 + .2*A + .1*B"
  at <- \(d, id, on = "y") d@layout[[on]][match(id, d@layout$id)]
  apart <- \(d, ids = c("M1", "M2"), ...) abs(diff(at(d, ids, ...)))
  wide <- 2 * path_observed_half + path_passed_sep
  d <- ob_path_diagram(model)
  expect_equal(apart(d), wide)
  expect_equal(nrow(check_diagram(ggdiagram() + d, width = 6, height = 4)), 0)
  # the other layers are as they were
  expect_lt(apart(d, c("A", "B")), 3)
  expect_equal(apart(ob_path_diagram(model, direction = "down"), on = "x"), wide)
  # three predictors, or two outcomes
  three <- "M1 ~ A + B + C\nM2 ~ A + B + C\nY ~ M1 + M2 + A + B + C"
  outcomes <- "M1 ~ A + B\nM2 ~ A + B\nY1 ~ M1 + M2 + A + B\nY2 ~ M1 + M2 + A + B"
  for (m in c(three, outcomes)) {
    d <- ob_path_diagram(m)
    expect_equal(apart(d), wide)
    expect_false("arrow_through_shape" %in% check_diagram(ggdiagram() + d, width = 6, height = 4)$problem)
  }
  # one direct path goes between them as it is, and so do none
  one <- "M1 ~ X\nM2 ~ X\nY ~ M1 + M2 + X"
  expect_lt(apart(ob_path_diagram(one)), 3)
  expect_lt(apart(ob_path_diagram("M1 ~ A + B\nM2 ~ A + B\nY ~ M1 + M2")), 3)
  # a distance that is given is kept
  expect_equal(apart(ob_path_diagram(model, node_sep = 1)), 2 * path_observed_half + 1)
  expect_equal(apart(ob_path_diagram(model, node_spacing = 3)), 3)
  old <- options(ggdiagram.node_sep = 0.5)
  on.exit(options(old))
  expect_equal(apart(ob_path_diagram(model)), 2 * path_observed_half + 0.5)
})

test_that("a path around one variable is clear of those after it (#10)", {
  skip_on_cran()
  m <- "tut ~ prior\neff ~ tut + prior\nanx ~ tut + prior\nmath ~ eff + anx + cp*tut + prior"
  through <- function(model, ...) {
    p <- ggdiagram() + ob_path_diagram(model, ...)
    sum(as.data.frame(check_diagram(p, width = 8, height = 5))$problem == "arrow_through_shape")
  }
  with_cov <- paste0(m, "\neff ~~ anx")
  expect_equal(through(with_cov, residuals = "none"), 0)
  expect_equal(through(with_cov, residuals = "variance"), 0)
  expect_equal(through(m, residuals = "none", direction = "down"), 0)
  dg <- ob_path_diagram(with_cov, residuals = "none")
  bend <- path_cross_bend(dg, "prior", "math")
  # around eff, which is above, or anx, below
  expect_gt(abs(bend), .5)
  # an arc that is clear stays as it was
  expect_null(path_clear_bend(dg, "prior", "math", bend))
  # the label is not beside the covariance, which crosses its path
  cp <- dg@paths["math ~ tut"]
  expect_lt(cp@label@center@x, dg@observed["eff"]@center@x - .4)
})
