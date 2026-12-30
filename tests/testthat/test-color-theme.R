model <- "F =~ .8*x1 + .7*x2 + .6*x3\nG =~ .7*x4 + .8*x5\nG ~ .5*F"
paths <- "m ~ .5*x + .3*z\ny ~ .4*m + .2*x\nx ~~ .3*z"
fills <- \(o) stats::setNames(rep_len(o@fill, o@length), o@id)
lines <- \(o) stats::setNames(rep_len(o@color, o@length), o@id)

# the colors of all the connectors of a diagram
connector_colors <- function(dg) {
  unlist(lapply(names(dg@recipes), \(i) {
    stats::setNames(path_connector_object(dg, i)@color, i)
  }))
}

test_that("the colors of each theme can be read and told apart", {
  distance <- \(x) {
    d <- as.matrix(stats::dist(farver::decode_colour(x, to = "lab")))
    min(d[upper.tri(d)])
  }
  for (name in names(color_themes)) {
    theme <- color_theme(name)
    expect_gt(contrast_ratio(theme@ink, theme@paper), 4.5)
    for (color in theme@colors) {
      expect_gte(contrast_ratio(color, theme@paper), 4.5)
    }
    # text in shapes is the ink, or black or white
    for (fill in c(theme@fill, theme@second, theme@third)) {
      text <- vapply(c(theme@ink, "black", "white"), contrast_ratio, numeric(1), behind = fill)
      expect_gte(max(text), 4.5)
    }
    withr::with_options(list(ggdiagram.theme = name), {
      for (color in theme@colors) {
        expect_gte(contrast_ratio(theme@ink, page_tint(color, 0.3)), 4.5)
      }
    })
    if (length(theme@colors) > 0) {
      expect_length(theme@colors, 6)
      expect_gt(distance(theme@colors), 20)
    }
    expect_gt(distance(c(theme@fill, theme@second, theme@third)), 10)
  }
})

test_that("color_theme() starts from a theme and changes it", {
  expect_equal(color_theme()@name, "gray")
  own <- color_theme("ocean", fill = "ivory", colors = c("red4", "navy"))
  expect_equal(own@fill, "ivory")
  expect_equal(own@second, color_themes$ocean$second)
  expect_equal(own@colors, c("red4", "navy"))
  expect_length(color_theme("ocean", colors = character(0))@colors, 0)
  expect_equal(color_theme(own, ink = "black")@fill, "ivory")
  withr::with_options(list(ggdiagram.theme = own), expect_equal(color_theme()@fill, "ivory"))
  expect_equal(eval(str2lang(color_theme_code(own))), own)
  expect_output(print(own), "fill +ivory")
  expect_output(print(color_theme("gray")), "colors +none")
  expect_error(color_theme("purple"), "must be one of")
  expect_error(color_theme("ocean", fill = "no color"), "fill")
  expect_error(color_theme("ocean", colors = 1:3), "colors")
  expect_warning(color_theme("ocean", ink = "gray90"), class = "ggdiagram_low_contrast")
})

test_that("a theme sets the colors that nothing else sets", {
  withr::local_options(ggdiagram.theme = "slate")
  slate <- color_theme("slate")
  expect_equal(ob_circle()@fill, slate@fill)
  expect_equal(diagram_option("ink"), slate@ink)
  p <- ggdiagram() + ob_circle(label = "a")
  expect_equal(ggplot2::calc_element("plot.background", p$theme)$fill, slate@paper)
  # another option, or a color that is given, wins
  withr::with_options(list(ggdiagram.fill = "navy"), {
    expect_equal(ob_circle()@fill, "navy")
    expect_equal(diagram_option("ink"), slate@ink)
  })
  expect_equal(ob_circle(fill = "gold")@fill, "gold")
  # the settings say so
  s <- diagram_settings()
  expect_equal(s$option[s$changed], "ggdiagram.theme")
  expect_equal(s$value[s$option == "ggdiagram.ink"], "\"#F3EFE4\"")
  expect_equal(options_code(), "options(\n  ggdiagram.theme = \"slate\"\n)")
  # black is not the default when a theme has another
  withr::local_options(ggdiagram.ink = "black")
  expect_match(options_code(), "ggdiagram.ink = \"black\"", fixed = TRUE)
  withr::local_options(ggdiagram.ink = NULL, ggdiagram.theme = color_theme("slate", fill = "navy"))
  expect_match(options_code(), "color_theme(\"slate\", fill = \"navy\")", fixed = TRUE)
})

test_that("path diagrams are as they were without a theme", {
  skip_on_cran()
  plain <- ob_path_diagram(model)
  expect_true(all(is.na(fills(plain@observed))))
  expect_equal(unique(connector_colors(plain)), "black")
})

test_that("constructs color their indicators and loadings", {
  skip_on_cran()
  withr::local_options(ggdiagram.theme = "ocean")
  theme <- color_theme()
  dg <- ob_path_diagram(model)
  k <- theme@colors
  expect_equal(lines(dg@latent)[c("F", "G")], c(F = k[1], G = k[2]))
  expect_equal(unname(lines(dg@observed)[paste0("x", 1:5)]), k[c(1, 1, 1, 2, 2)])
  expect_equal(fills(dg@observed)[["x1"]], page_tint(k[1], 0.15))
  expect_equal(fills(dg@latent)[["F"]], page_tint(k[1], 0.3))
  cl <- connector_colors(dg)
  expect_equal(cl[["F =~ x1"]], k[1])
  expect_equal(cl[["x4 ~~ x4"]], k[2])
  expect_equal(cl[["F ~~ F"]], k[1])
  expect_equal(cl[["G ~ F"]], theme@ink)
  # colors stay when the diagram is changed
  moved <- nudge(dg, x = 1, id = "x1")
  expect_equal(connector_colors(moved), cl)
  expect_equal(nrow(check_diagram(ggdiagram() + dg, ignore = c("text_fit"), width = 9, height = 7)), 0)
  # an indicator of both is neutral, and its loadings are not
  both <- ob_path_diagram(paste0(model, "\nF =~ .3*x4"))
  expect_equal(fills(both@observed)[["x4"]], theme@fill)
  expect_equal(connector_colors(both)[c("F =~ x4", "G =~ x4")], c("F =~ x4" = k[1], "G =~ x4" = k[2]))
  expect_equal(connector_colors(both)[["x4 ~~ x4"]], theme@ink)
})

test_that("general and higher-order factors are neutral", {
  skip_on_cran()
  withr::local_options(ggdiagram.theme = "ocean")
  theme <- color_theme()
  higher <- ob_path_diagram("a =~ .7*x1 + .7*x2\nb =~ .7*x3 + .7*x4\nh =~ .7*a + .7*b")
  expect_equal(fills(higher@latent)[["h"]], theme@fill)
  expect_equal(connector_colors(higher)[["h =~ a"]], theme@ink)
  expect_equal(lines(higher@latent)[["b"]], theme@colors[2])
  bifactor <- ob_path_diagram(
    "g =~ .6*x1 + .6*x2 + .6*x3 + .6*x4\na =~ .4*x1 + .4*x2\nb =~ .4*x3 + .4*x4\ng ~~ 0*a\ng ~~ 0*b\na ~~ 0*b"
  )
  expect_equal(fills(bifactor@latent)[["g"]], theme@fill)
  expect_equal(lines(bifactor@observed)[["x1"]], theme@colors[1])
})

test_that("other models are colored by role", {
  skip_on_cran()
  withr::local_options(ggdiagram.theme = "ocean")
  theme <- color_theme()
  dg <- ob_path_diagram(paths)
  expect_equal(
    fills(dg@observed)[c("x", "z", "m", "y")],
    c(x = theme@second, z = theme@second, m = theme@fill, y = theme@third)
  )
  expect_equal(unique(connector_colors(dg)), theme@ink)
  one <- ob_path_diagram("F =~ .8*x1 + .7*x2\nF ~ .4*z")
  expect_equal(fills(one@latent), c(F = theme@second))
  expect_equal(unique(fills(one@observed)), theme@fill)
  # too many constructs for the theme, or a theme with no colors
  withr::local_options(ggdiagram.theme = color_theme("ocean", colors = "navy"))
  expect_equal(unique(fills(ob_path_diagram(model)@latent)), theme@second)
  expect_error(ob_path_diagram(model, color_by = "construct"), "2 latent variables")
  withr::local_options(ggdiagram.theme = "gray")
  expect_equal(unique(fills(ob_path_diagram(model)@latent)), "#D9D9D9")
})

test_that("color_by chooses what colors stand for", {
  skip_on_cran()
  dg <- ob_path_diagram(paths, color_by = "variable")
  k <- stats::setNames(color_themes$ocean$colors[1:4], dg@layout$id)
  expect_equal(lines(dg@observed)[names(k)], k)
  cl <- connector_colors(dg)
  expect_equal(cl[["y ~ x"]], k[["x"]])
  expect_equal(cl[["y ~ m"]], k[["m"]])
  expect_equal(cl[["m ~~ m"]], k[["m"]])
  expect_equal(cl[["x ~~ z"]], "black")
  # without a theme, text can be read on a dark fill
  role <- ob_path_diagram(paths, color_by = "role")
  expect_equal(fills(role@observed)[["y"]], color_themes$ocean$third)
  expect_equal(fills(role@observed)[["m"]], color_themes$ocean$fill)
  expect_false("low_contrast" %in% check_diagram(ggdiagram() + role)$problem)
  withr::local_options(ggdiagram.theme = "slate")
  for (none in list("none", FALSE)) {
    expect_equal(unique(fills(ob_path_diagram(model, color_by = none)@latent)), diagram_option("fill"))
  }
  expect_error(ob_path_diagram(model, color_by = "factor"), "color_by")
})

test_that("colors given by the makers of parts are kept", {
  skip_on_cran()
  withr::local_options(ggdiagram.theme = "ocean")
  dg <- ob_path_diagram(
    model,
    latent = redefault(ob_latent, fill = "gold"),
    path = redefault(connect, color = "red", resect = 2)
  )
  expect_equal(unique(fills(dg@latent)), "gold")
  expect_equal(connector_colors(dg)[["F =~ x1"]], "red")
  expect_equal(connector_colors(dg)[["x1 ~~ x1"]], color_theme()@colors[1])
  expect_equal(fills(restyle(dg, "x1", fill = "pink")@observed)[["x1"]], "pink")
})

test_that("diagrams of groups are colored alike", {
  skip_on_cran()
  withr::local_options(ggdiagram.theme = "ocean")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\nspeed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939,
    group = "school"
  )
  k <- color_theme()@colors
  for (dg in ob_path_diagram(fit)@groups) {
    expect_equal(lines(dg@latent), c(visual = k[1], speed = k[2]))
  }
  combined <- ob_path_diagram(fit, groups = "combined", color_by = "none")
  expect_equal(unique(fills(combined@latent)), color_theme()@fill)
})

test_that("graphs fill exposures and outcomes with the theme's colors", {
  skip_on_cran()
  edges <- data.frame(from = c("z", "z", "x"), to = c("x", "y", "y"))
  nodes <- data.frame(id = c("x", "y"), type = c("exposure", "outcome"))
  now <- \() fills(ob_graph(edges, nodes)@nodes)
  expect_equal(now()[c("x", "y")], c(x = "#DEEFEC", y = "#FFF2E8"))
  withr::local_options(ggdiagram.theme = "slate")
  theme <- color_theme()
  expect_equal(now()[c("x", "y", "z")], c(x = theme@second, y = theme@third, z = theme@fill))
})

test_that("labels do not match the fill of a curve that they are under", {
  skip_on_cran()
  a <- ob_circle(fill = "pink")
  b <- ob_circle(ob_point(6, 0), fill = "pink")
  # the fill of the last label
  box <- \(...) {
    d <- Filter(\(d) "label" %in% names(d), ggplot2::ggplot_build(Reduce(`+`, list(...), ggdiagram()))@data)
    unique(as.character(d[[length(d)]]$fill))
  }
  for (curve in list(ob_covariance(a, b, looseness = 1.5), connect(a, b, arc_bend = 0.5))) {
    y <- curve@midpoint()@y * 0.6
    under <- ob_segment(ob_point(2, y), ob_point(4, y), label = "x")
    expect_identical(box(a, b, curve, under), "white")
    # a filled shape there is still found
    shape <- ob_rectangle(ob_point(3, y), width = 4, height = 4, fill = "navy")
    expect_identical(box(a, b, curve, shape, under), "#000080")
  }
})
