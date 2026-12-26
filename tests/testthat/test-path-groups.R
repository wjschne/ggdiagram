# a table of two groups, with estimates, so that nothing is fitted
group_table <- function() {
  data.frame(
    lhs = c("y", "y", "z", "y", "z"),
    op = c("~", "~", "~", "~~", "~~"),
    rhs = c("x", "w", "y", "y", "z"),
    group = rep(c("men", "women"), each = 5),
    label = rep(c("a", "", "", "", ""), 2),
    free = c(1, 2, 0, 3, 4, 5, 6, 0, 7, 8),
    est = c(.3, .2, 1, .8, .7, .3, .4, 1, .6, .5),
    std.all = c(.31, .21, .9, .81, .71, .32, .41, .8, .61, .51)
  )
}
label_of <- \(d, id) d@recipes[[id]]$args$label@label
color_of <- \(d, id) d@paths[id]@color

test_that("each group has its own estimates in the same layout", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table())
  expect_named(dg@groups, c("men", "women"))
  expect_equal(label_of(dg@groups$men, "y ~ w"), ".21")
  expect_equal(label_of(dg@groups$women, "y ~ w"), ".41")
  expect_equal(dg@groups$men@layout, dg@groups$women@layout)
  expect_output(print(dg), "groups: men, women")
  # numbers are named as groups
  pt <- group_table()
  pt$group <- rep(1:2, each = 5)
  expect_named(ob_path_diagram(pt)@groups, c("Group 1", "Group 2"))
  # a model of one group has none
  expect_length(ob_path_diagram("y ~ .3*x")@groups, 0)
})

test_that("a fit's groups match lavaan", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = "loadings"
  )
  pe <- lavaan::parameterEstimates(fit)
  pe <- pe[pe$op %in% c("=~", "~~"), ]
  for (style in c("variance", "error")) {
    dg <- ob_path_diagram(fit, estimates = "est", residuals = style)
    expect_named(dg@groups, c("Pasteur", "Grant-White"))
    for (g in 1:2) {
      d <- dg@groups[[g]]
      text <- path_label_text(d)
      text <- text[nzchar(text)]
      own <- pe[pe$group == g, ]
      id <- sub(paste0("^", path_label_mark), "", names(text))
      id <- sub(paste0("^", path_error_label_mark, "e_(.*)$"), "\\1 ~~ \\1", id)
      expect_setequal(id, paste(own$lhs, own$op, own$rhs))
      expect_equal(
        as.numeric(text),
        own$est[match(id, paste(own$lhs, own$op, own$rhs))],
        tolerance = 0.0051
      )
    }
  }
  keys <- path_across_keywords(dg)
  expect_setequal(keys$equal, c("visual =~ x2", "visual =~ x3", "speed =~ x8", "speed =~ x9"))
  expect_setequal(keys$fixed, c("visual =~ x1", "speed =~ x7"))
})

test_that("parameters are known to be equal, fixed, or free", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table()) |>
    restyle("equal", color = "red") |>
    restyle("fixed", color = "blue") |>
    restyle("free labels", size = 20)
  for (d in dg@groups) {
    expect_equal(color_of(d, "y ~ x"), "red")
    expect_equal(color_of(d, "z ~ y"), "blue")
    expect_equal(d@paths["y ~ w"]@label@size, 20)
  }
  # an equality between two labels
  pt <- group_table()
  pt$label[c(2, 7)] <- c("b1", "b2")
  pt <- rbind(pt, data.frame(
    lhs = "b1", op = "==", rhs = "b2", group = 0, label = "", free = 0, est = 0, std.all = NA
  ))
  expect_true("y ~ w" %in% path_across_keywords(ob_path_diagram(pt))$equal)
  # only for models with groups
  expect_error(restyle(ob_path_diagram("y ~ x"), "free", color = "red"), "does not have")
})

test_that("changes are made in every group, or in some", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table())
  one <- restyle(dg, "y ~ x", color = "red", group = "women")
  expect_equal(color_of(one@groups$women, "y ~ x"), "red")
  expect_false(identical(color_of(one@groups$men, "y ~ x"), "red"))
  gone <- omit(dg, "y ~ w", group = "men")
  expect_false("y ~ w" %in% names(gone@groups$men@recipes))
  expect_true("y ~ w" %in% names(gone@groups$women@recipes))
  bare <- omit(dg, "y ~ x label", group = "men")
  has_label <- \(d) S7::S7_inherits(d@paths["y ~ x"]@label, ob_label)
  expect_false(has_label(bare@groups$men))
  expect_true(has_label(bare@groups$women))
  # a value for each part, where a group does not have them all
  each <- restyle(gone, c("y ~ w", "z ~ y"), color = c("red", "blue"))
  expect_equal(color_of(each@groups$men, "z ~ y"), "blue")
  expect_equal(color_of(each@groups$women, "y ~ w"), "red")
  # moved together
  far <- nudge(one, y = 2, id = "z") |> place("w", from = "x", where = "left")
  y <- \(d) d@observed["z"]@center@y
  expect_equal(y(far@groups$men), y(dg) + 2)
  expect_equal(far@groups$men@layout, far@groups$women@layout)
  expect_equal(color_of(far@groups$women, "y ~ x"), "red")
  # with `@`
  far@observed["x"]@fill <- "gold"
  far@variances@color <- "gray50"
  expect_equal(far@groups$women@observed["x"]@fill, "gold")
  expect_equal(unique(far@groups$women@variances@color), "gray50")
  expect_equal(label_of(far@groups$women, "y ~ w"), ".41")
  # an item of restyle_each() is the group's own
  text <- restyle_each(dg, "y ~ w", label = paste0(.x@label@label, "!"))
  expect_equal(text@groups$women@paths["y ~ w"]@label@label, ".41!")
  expect_equal(align_labels(dg, "paths", position = 0.4)@groups$men@alignments[[1]]$position, 0.4)
})

test_that("a group can lack parameters and variables", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  pt <- group_table()
  pt <- pt[!(pt$group == "women" & pt$rhs == "w"), ]
  dg <- ob_path_diagram(pt)
  expect_setequal(dg@groups$men@layout$id, c("x", "w", "y", "z"))
  expect_setequal(dg@groups$women@layout$id, c("x", "y", "z"))
  expect_false("y ~ w" %in% names(dg@groups$women@recipes))
  expect_no_error(place(dg, "w", from = "x", where = "left"))
  expect_no_error(restyle_each(dg, c(w = "red", x = "blue"), color = .x))
  expect_equal(label_of(ob_path_diagram(pt, groups = "combined"), "y ~ w"), ".21 / \u2013")
})

test_that("a combined diagram has the estimates of every group", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table(), estimates = "est", groups = "combined")
  expect_length(dg@groups, 0)
  expect_equal(label_of(dg, "y ~ w"), "0.20 / 0.40")
  expect_equal(label_of(dg, "y ~ x"), "0.30")
  expect_equal(dg@recipes[["y ~~ y"]]$args$label, "0.80 / 0.60")
  expect_equal(color_of(restyle(dg, "equal", color = "red"), "y ~ x"), "red")
  expect_error(show_variance(dg), "combines several groups")
})

test_that("groups are drawn in facets", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table())
  p <- ggdiagram() + dg
  built <- ggplot2::ggplot_build(p)
  expect_equal(as.character(built@layout$layout$.group), c("men", "women"))
  # a facet given by the user is kept
  one_row <- ggdiagram() + ggplot2::facet_wrap(~.group, nrow = 1) + dg
  expect_equal(one_row$facet$params$nrow, 1)
  shares <- show_variance(ob_path_diagram(group_table(), residuals = "none"))@shares
  expect_equal(shares$share[shares$group == "women" & shares$id == "y"], c(0.39, 0.61))
})

test_that("group names that cannot be used are explained", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table())
  expect_error(restyle(dg, "y ~ x", color = "red", group = "boys"), "\"men\" and \"women\"")
  expect_error(omit(ob_path_diagram("y ~ x"), "y ~ x", group = "men"), "several")
  expect_error(ob_path_diagram(group_table(), groups = "men"), "separate")
  g <- ob_graph(data.frame(from = "a", to = "b"))
  expect_error(restyle(g, "a", fill = "red", group = "men"), "only for diagrams")
})

test_that("styles set with @ are kept in every group when parts are redrawn", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  dg <- ob_path_diagram(group_table())
  dg@paths@color <- "red"
  dg <- nudge(dg, 0, 1, id = "y")
  for (g in dg@groups) {
    expect_equal(unique(g@paths@color), "red")
  }
})
