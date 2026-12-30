# x and w predict m; x, w, and m predict y
i_table <- function() {
  d <- data.frame(
    lhs = c("m", "m", "y", "y", "y", "x", "m", "y"),
    op = c("~", "~", "~", "~", "~", "~~", "~~", "~~"),
    rhs = c("x", "w", "x", "w", "m", "w", "m", "y"),
    est = c(.5, .1, .3, -.2, .4, .2, 1, 1)
  )
  d$std.all <- d$est
  d$std.lower <- d$est - .15
  d$std.upper <- d$est + .15
  d
}
i_dg <- \(...) ob_path_diagram(i_table(), residuals = "none", ...)
regressions <- c("m ~ x", "m ~ w", "y ~ x", "y ~ w", "y ~ m")

test_that("bands are as wide as the ends of the intervals", {
  skip_on_cran()
  dg <- show_intervals(i_dg(), width = 6.5)
  expect_setequal(dg@intervals$id, regressions)
  expect_equal(dg@interval_settings$limit, .65)
  drawn <- path_draw_intervals(dg)
  expect_length(drawn$bands, 2)
  # each band has a piece inside the node and one along the path
  widths <- \(b) {
    o <- Filter(\(o) any(o@id %in% regressions), part_objects(b))
    vapply(o, \(o) o@linewidth * line_mm, 1) |>
      stats::setNames(vapply(o, \(o) o@id, ""))
  }
  pale <- widths(drawn$bands[[1]])
  dark <- widths(drawn$bands[[2]])
  expect_equal(pale[["m ~ x"]], 6.5)
  expect_equal(pale[["y ~ w"]], 3.5)
  # the interval of m ~ w holds zero
  expect_setequal(names(dark), setdiff(regressions, "m ~ w"))
  expect_equal(dark[["m ~ x"]], 3.5)
  expect_equal(dark[["y ~ w"]], .5)
  # the path has only its head and label over them
  lines <- part_objects(drawn$diagram@paths)
  expect_true(all(vapply(lines, \(o) o@linewidth, 1) == 0))
  # and its variables hide where the bands start
  expect_equal(drawn$diagram@observed["x"]@fill, "white")
  expect_length(dg@observed["x"]@fill, 0)
})

test_that("limit, color, and id are used", {
  skip_on_cran()
  dg <- show_intervals(i_dg(), paths_to("y"), limit = 1, color = c("orange", "purple"))
  expect_setequal(dg@intervals$id, c("y ~ x", "y ~ w", "y ~ m"))
  expect_equal(dg@interval_settings$limit, 1)
  expect_match(dg@interval_note, "orange paths are positive, and purple paths")
  expect_no_match(dg@interval_note, "no dark band")
  expect_match(show_intervals(i_dg())@interval_note, "no dark band")
  expect_match(show_intervals(i_dg())@interval_note, "Red paths are positive, and blue")
})

test_that("ends on one side are spread, and FALSE puts them back", {
  skip_on_cran()
  ends <- \(d) vapply(part_objects(d@paths), \(o) midpoint(o, position = 1)@y, 1) |>
    stats::setNames(vapply(part_objects(d@paths), \(o) o@id, ""))
  plain <- i_dg()
  dg <- show_intervals(plain)
  y <- sort(ends(dg)[c("y ~ x", "y ~ w", "y ~ m")])
  expect_equal(diff(unname(y))[1], diff(unname(y))[2])
  # one removed: the others close the gap
  fewer <- omit(dg, "y ~ x")
  expect_false("y ~ x" %in% fewer@intervals$id)
  left <- ends(fewer)[c("y ~ w", "y ~ m")]
  expect_equal(mean(left), dg@observed["y"]@center@y)
  off <- show_intervals(dg, FALSE)
  expect_equal(ends(off), ends(plain))
  expect_equal(nrow(off@intervals), 0)
  expect_length(off@interval_note, 0)
  # nothing is left when all are removed
  none <- omit(dg, "regressions")
  expect_equal(nrow(none@intervals), 0)
  expect_no_error(ggdiagram() + none)
})

test_that("intervals of a fit are its standardized ones", {
  skip_on_cran()
  fit <- lavaan::sem("x4 ~ x1\nx7 ~ x4 + x1", lavaan::HolzingerSwineford1939)
  dg <- show_intervals(ob_path_diagram(fit))
  s <- lavaan::standardizedSolution(fit)
  s <- s[s$op == "~", ]
  k <- match(dg@intervals$id, paste(s$lhs, s$op, s$rhs))
  expect_equal(dg@intervals$lower, as.numeric(s$ci.lower)[k])
  expect_equal(dg@intervals$upper, as.numeric(s$ci.upper)[k])
})

test_that("groups share a scale", {
  skip_on_cran()
  d <- rbind(cbind(i_table(), group = "a"), cbind(i_table(), group = "b"))
  k <- d$group == "b" & d$lhs == "y" & d$rhs == "m"
  d[k, c("std.all", "std.lower", "std.upper")] <- c(.8, .7, .9)
  dg <- show_intervals(ob_path_diagram(d, residuals = "none"))
  expect_equal(unname(vapply(dg@groups, \(g) g@interval_settings$limit, 1)), c(.9, .9))
  expect_equal(nrow(dg@intervals), 10)
  expect_setequal(dg@intervals$group, c("a", "b"))
  less <- omit(dg, "y ~ m", group = "a")
  expect_equal(nrow(less@intervals), 9)
  expect_equal(nrow(show_intervals(dg, FALSE)@intervals), 0)
})

test_that("arrows with units and different settings can be drawn together", {
  a <- ob_segment(ob_point(0, 0), ob_point(1, 1), length_head = grid::unit(2, "mm"), resect = 1)
  b <- ob_segment(ob_point(0, 1), ob_point(1, 2), length_head = grid::unit(4, "mm"), resect = 3)
  expect_length(as.geom(bind(c(a, b))), 2)
})

test_that("bands are not problems for check_diagram()", {
  skip_on_cran()
  p <- ggdiagram(font_size = 13) + show_intervals(i_dg(node_sep = 1, layer_sep = 2.6))
  expect_equal(nrow(check_diagram(p, width = 8, height = 5)), 0)
})

test_that("show_intervals() explains what it cannot do", {
  skip_on_cran()
  expect_error(show_intervals(ob_circle()), "ob_path_diagram")
  dg <- i_dg()
  expect_error(show_intervals(dg, width = -1), "width")
  expect_error(show_intervals(dg, limit = 0), "limit")
  expect_error(show_intervals(dg, color = "red"), "two colors")
  expect_error(show_intervals(dg, "covariances"), "must choose")
  expect_error(show_intervals(ob_path_diagram("y ~ x")), "no confidence intervals")
  cfa <- lavaan::cfa("f =~ x1 + x2 + x3", lavaan::HolzingerSwineford1939)
  expect_error(show_intervals(ob_path_diagram(cfa)), "loadings")
})
