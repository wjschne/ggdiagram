# Visual regression tests (TEST-5). Each plot is compared with its snapshot
# in _snaps/visual/. When a change to drawing is intended, review the new
# snapshots with testthat::snapshot_review() and accept them. vdiffr skips
# these tests on CRAN. Snapshots record drawing as it is, defaults included
# (e.g., the dark default fill of regular polygons).

skip_if_not_installed("vdiffr")
# vdiffr compares nothing on CRAN, so the plots are not built there either
# (they took 50 s of CRAN's 10-minute check)
skip_on_cran()

# Plots with label boxes that are sized to their text depend on the system's
# fonts, so they are compared only on Windows, where the snapshots are made
# (TEST-5). Shapes that polyclip combines can have the same outline with its
# points listed in another order, or chosen a little differently, on a Mac or
# in another version of R, so plots with `combined` shapes are compared only on
# Windows, too.
vis <- function(title, p, text_sized = FALSE, combined = FALSE) {
  if (text_sized || combined) {
    skip_on_os(c("mac", "linux", "solaris"))
  }
  vdiffr::expect_doppelganger(title, p)
}

# Shapes ----

test_that("points, segments, and lines are drawn", {
  vis(
    "points segments lines",
    ggdiagram() +
      ob_point(c(0, 1, 2), c(0, 1, 0), color = c("black", "firebrick", "royalblue"), size = 3) +
      ob_segment(ob_point(0, -1), ob_point(2, -0.5), label = "segment") +
      ob_line(slope = 0.5, intercept = -0.5, color = "gray50")
  )
})

test_that("circles, ellipses, and rectangles are drawn", {
  vis(
    "circles ellipses rectangles",
    ggdiagram() +
      ob_circle(ob_point(0, 0), radius = 1, label = "circle", fill = "gray90") +
      ob_ellipse(ob_point(3, 0), a = 1.2, b = 0.6, angle = 30, label = "ellipse") +
      ob_ellipse(ob_point(6, 0), a = 1, m1 = 4, label = "superellipse") +
      ob_rectangle(ob_point(9, 0), width = 2, height = 1.2, vertex_radius = 0.2, label = "rectangle")
  )
})

test_that("rectangles with round ends are drawn", {
  vis(
    "stadiums",
    ggdiagram() +
      ob_rectangle(ob_point(0, 0), width = 2, height = 0.8, vertex_radius = 0.4, label = "start", fill = "gray90") +
      ob_rectangle(ob_point(3, 0), width = 2, height = 0.8, vertex_radius = 5, angle = 30, color = "firebrick")
  )
})

test_that("polygons, regular polygons, stars, and Reuleaux polygons are drawn", {
  vis(
    "polygons",
    ggdiagram() +
      ob_polygon(ob_point(c(0, 1.5, 1, -0.5), c(0, 0, 1.5, 1)), label = "polygon", fill = "gray90") +
      ob_ngon(ob_point(3.5, 0.5), n = 6, radius = 1, label = "hexagon") +
      ob_star(ob_point(6.5, 0.5), n = 5, radius = 1, label = "star", fill = "gold") +
      ob_reuleaux(ob_point(9.5, 0.5), n = 3, radius = 1, label = "Reuleaux") +
      ob_intercept(ob_point(12, 0.5), label = "1")
  )
})

test_that("trapezoids and parallelograms are drawn", {
  vis(
    "trapezoids",
    ggdiagram() +
      ob_trapezoid(ob_point(0, 0), width = 3, height = 1, label = "trapezoid", fill = "gray90") +
      ob_parallelogram(ob_point(4, 0), width = 3, height = 1, label = "parallelogram", fill = "lightblue") +
      ob_trapezoid(ob_point(8, 0), width = 3, height = 1, left_angle = 90, right_angle = 120, vertex_radius = 0.1, fill = "wheat") +
      ob_trapezoid(ob_point(11, 0), width = 2, height = 1, angle = 90, color = "firebrick", fill = "white")
  )
})

test_that("block arrows with one and two heads are drawn", {
  vis(
    "block arrows",
    ggdiagram() +
      ob_block_arrow(ob_point(0, 0), width = 3, height = 1, label = "next", fill = "gray90") +
      ob_double_arrow(ob_point(4, 0), width = 3, height = 1, fill = "lightblue") +
      ob_block_arrow(ob_point(8, 0), width = 3, height = 1.2, head_length = 1, shaft_height = 0.3, vertex_radius = 0.05, fill = "wheat") +
      ob_block_arrow(ob_point(11, 0), width = 2, height = 1, angle = 90, color = "firebrick", fill = "white")
  )
})

test_that("cylinders are drawn with their rims", {
  vis(
    "cylinders",
    ggdiagram() +
      ob_cylinder(ob_point(0, 0), width = 1.5, height = 2, label = "data", fill = "lightblue") +
      ob_cylinder(ob_point(3, 0), width = 1, height = 2.5, angle = 90, color = "firebrick", fill = "wheat") +
      ob_cylinder(ob_point(6, 0), color = NA, fill = "gray60") +
      reflect(ob_cylinder(ob_point(8, 1), fill = "gray90", linewidth = 1), ob_line(slope = 0, intercept = 0))
  )
})

test_that("callouts are drawn with their pointers", {
  vis(
    "callouts",
    ggdiagram() +
      ob_point(c(0, 4, 8), 0) +
      ob_callout(ob_point(-1, 2), pointer = ob_point(0, 0), label = "rectangle", fill = "gray90") +
      ob_callout(ob_point(5.5, 1.5), pointer = ob_point(4, 0), type = "ellipse", fill = "lightblue") +
      ob_callout(ob_point(8, 2.5), width = 2.5, pointer = ob_point(8, 0), vertex_radius = 0.3, color = "firebrick", fill = "white")
  )
})

test_that("clouds and cloud callouts are drawn", {
  vis(
    "clouds",
    ggdiagram() +
      ob_cloud(ob_point(c(0, 3.5), 0), width = 2.5, height = 1.5, puffs = c(10, 7), puff_arc = c(135, 170), fill = "white", color = "black") +
      ob_point(7, -1.5) +
      ob_callout(ob_point(6, 0.5), width = 2.5, height = 1.4, pointer = ob_point(7, -1.5), type = "cloud", fill = "lightblue", color = "black")
  )
})

test_that("arcs, wedges, and circular segments are drawn", {
  vis(
    "arcs",
    ggdiagram() +
      ob_arc(ob_point(0, 0), radius = 1, start = 0, end = 135, label = "arc") +
      ob_wedge(ob_point(3, 0), radius = 1, start = 30, end = 150, fill = "steelblue") +
      ob_circular_segment(ob_point(6, 0), radius = 1, start = 200, end = 340, fill = "gray60")
  )
})

test_that("paths, Bezier curves, braces, and functions are drawn", {
  vis(
    text_sized = TRUE,
    "paths curves braces functions",
    ggdiagram() +
      ob_path(ob_point(c(0, 1, 2, 3), c(0, 1, 0, 1)), label = "path") +
      ob_bezier(ob_point(c(4, 5, 6, 7), c(0, 2, -1, 1)), label = "Bezier") +
      ob_brace(ob_point(0, -1), ob_point(3, -1), label = "brace") +
      ob_function(\(x) sin(x * pi), xlim = c(4, 7), origin = ob_point(0, -2), label = "sine")
  )
})

test_that("shapes are reflected across lines and through points", {
  m <- ob_line(slope = 1, intercept = -1)
  shapes <- ob_shape_list(list(
    ob_polygon(ob_point(c(0, 2, 1), c(2, 2, 4)), fill = "steelblue", label = "P"),
    ob_star(ob_point(-1, 4), radius = 0.8, angle = 10, fill = "gold"),
    ob_arc(ob_point(1, 6), radius = 1, start = 0, end = 120, arrow_head = arrowhead()),
    ob_brace(ob_point(-2, 1), ob_point(0, 0)),
    ob_segment(ob_point(-2, 6), ob_point(-1, 7.5), label = "s", arrow_head = arrowhead())
  ))
  vis(
    "reflect",
    ggdiagram() +
      m +
      shapes +
      reflect(shapes, m, color = "firebrick") +
      ob_point(4, 2) +
      reflect(shapes[[2]], ob_point(4, 2), fill = "orange")
  )
})

test_that("labels are drawn with their styles and placements", {
  p <- ob_point(0, 0)
  vis(
    "labels",
    ggdiagram() +
      p +
      ob_label("**bold** and *italic*", center = ob_point(0, 2)) +
      ob_label("angled", center = ob_point(3, 2), angle = 30, fill = "gray90") +
      ob_label("north") |> place(p, where = "north", sep = 0.2) +
      ob_label("east") |> place(p, where = "east", sep = 0.2) +
      ob_label("southwest") |> place(p, where = "southwest", sep = 0.2) +
      ggplot2::expand_limits(x = c(-3, 5), y = c(-2, 3))
  )
})

test_that("arrays and grids of shapes are drawn", {
  vis(
    "arrays and grids",
    ggdiagram() +
      ob_array(ob_circle(radius = 0.5), k = 4, sep = 0.3, label = paste0("c", 1:4)) +
      ob_array(ob_rectangle(ob_point(0, -3), width = 1, height = 0.6), k = c(2, 3), sep = 0.2)
  )
})

# Connectors ----

test_that("labels share a size", {
  steps <- ob_label(
    c("Start", "A much longer step", "Two<br>lines"),
    ob_point(0, c(3, 1.5, 0)),
    fill = "lightblue",
    same_width = TRUE,
    same_height = TRUE
  )
  vis(
    "labels of the same size",
    ggdiagram() +
      steps +
      connect(steps[1:2], steps[2:3]) +
      connect(steps[1], steps[3], arc_bend = -0.6),
    text_sized = TRUE
  )
})

test_that("marks are drawn on lines", {
  vis(
    "marks",
    ggdiagram() +
      ob_segment(
        ob_point(0, 4:0),
        ob_point(4, 4.5:0.5),
        color = c("black", "firebrick", "black", "black", "black"),
        mark = list(
          mark_ticks(2),
          mark_slash(),
          mark_cross(color = "navy"),
          mark_chevron(2, position = c(0.25, 0.75)),
          mark_dot()
        )
      ) +
      ob_arc(ob_point(6, 1), radius = 1, start = 0, end = 180, mark = "ticks") +
      ob_bezier(ob_point(c(5, 6, 7), c(3, 5, 3)), mark = "chevron")
  )
})

test_that("waves are drawn along lines", {
  vis(
    "waves",
    ggdiagram() +
      ob_segment(
        ob_point(0, 3:1),
        ob_point(5, 3:1),
        arrow_head = arrowhead(),
        distort = c("snake", "zigzag", wave_coil(3, 5, 4)),
        label = c(NA, NA, "spring")
      ) +
      ob_bezier(ob_point(c(0, 2.5, 5), c(-1, 1, -1)), distort = "coil"),
    combined = TRUE
  )
})

test_that("shares of variance are drawn in path diagrams", {
  d <- ob_path_diagram(
    "
    F1 =~ .8*x1 + .6*x2
    F2 =~ .9*x3 + .7*x4
    F3 =~ .7*x5 + .6*x6
    F3 ~ .5*F1 + .5*F2
    F1 ~~ .5*F2
    ",
    residuals = "none"
  )
  # labels on curved paths have boxes, which are sized to their text
  vis("variance-r2", ggdiagram() + show_variance(d), text_sized = TRUE)
  # the snapshot device does not draw the lines of the shared part, and warns
  # so once
  suppressWarnings(vis(
    "variance-origin",
    ggdiagram() + show_variance(d, "origin", fill = c("#8DB7CF", "#F2B880", "#A8CF9A")),
    text_sized = TRUE
  ))
})

test_that("shadows are drawn under shapes", {
  vis(
    "shadows",
    ggdiagram() +
      ob_circle(radius = 1, fill = "gray90", shadow = shadow_drop()) +
      ob_rectangle(
        ob_point(3, 0),
        width = 2,
        height = 1.5,
        vertex_radius = 0.2,
        fill = "white",
        shadow = shadow_drop(x_offset = -2, y_offset = 2, color = "steelblue")
      ) +
      ob_star(ob_point(6, 0), fill = "gold", shadow = shadow_drop(blur = 1))
  )
})

# vdiffr's SVG engine does not draw patterns, which need clipping paths, so
# they are checked by value in test-pattern.R

# vdiffr's SVG engine does not draw grid gradients, so gradients are checked
# by value in test-connect-gradient.R
test_that("connectors are drawn straight, as arcs, and as elbows", {
  a <- ob_circle(ob_point(0, 0), radius = 0.5, label = "A")
  b <- ob_rectangle(ob_point(4, 2), width = 1.2, height = 0.8, label = "B")
  c <- ob_circle(ob_point(4, -2), radius = 0.5, label = "C")
  vis(
    text_sized = TRUE,
    "connectors",
    ggdiagram() +
      a + b + c +
      connect(a, b, label = "straight") +
      connect(a, c, arc_bend = 0.4, label = "arc") +
      connect_elbow(b, c, label = "elbow")
  )
})

test_that("labels wrap to a width and align", {
  text <- "Send the *revised* form to the **review** committee"
  box <- redefault(ob_rectangle, width = 3, height = 2.2, fill = "gray90")
  note <- ob_label(
    text, ob_point(4, -3), text_width = 3, label.color = "firebrick",
    label.padding = ggplot2::margin(4, 4, 4, 4)
  )
  last <- box(ob_point(8, 0), angle = 30, label = ob_label(text, text_width = 2.6, angle = 30, fill = NA))
  vis(
    text_sized = TRUE,
    "wrapped labels",
    ggdiagram() +
      box(label = ob_label(text, text_width = 2.6, halign = 0, fill = NA)) +
      box(ob_point(4, 0), label = ob_label(text, text_width = 2.6, halign = 1, fill = NA)) +
      last +
      note +
      connect(last, note)
  )
})

test_that("labels wrap to the room in their shapes", {
  l <- ob_label("Send the *revised* form to the **review** committee", text_width = Inf, fill = NA)
  vis(
    text_sized = TRUE,
    "labels fitted to shapes",
    ggdiagram() +
      ob_rectangle(width = 3, height = 2, label = l) +
      ob_circle(ob_point(3.5, 0), radius = 1.2, label = l) +
      ob_parallelogram(ob_point(7, 0), width = 3.4, height = 1.6, label = l) +
      ob_callout(ob_point(0, -3), width = 2.6, height = 1.6, pointer = ob_point(1.5, -5), label = l, fill = "gray90") +
      ob_cloud(ob_point(3.5, -3), width = 3.2, height = 2.2, label = l, fill = "gray90") +
      ob_ngon(ob_point(7, -3), n = 6, radius = 1.3, label = l, fill = "gray90")
  )
})

test_that("connectors are cut back to the boxes of labels", {
  pad <- ggplot2::margin(4, 4, 4, 4)
  a <- ob_label("Start", fill = "lightblue", label.padding = pad)
  b <- ob_label("A longer step", center = ob_point(0, -2), fill = "lightblue",
                label.padding = pad)
  c <- ob_label("Turned", center = ob_point(3, -2), angle = 30, fill = "gold",
                label.padding = pad)
  d <- ob_label("End", center = ob_point(3, 0.5), fill = "lightblue",
                label.padding = pad)
  vis(
    text_sized = TRUE,
    "connectors to labels",
    ggdiagram() +
      a + b + c + d +
      connect(a, b) +
      connect(b, c) +
      connect(a, d, arc_bend = 0.4) +
      connect_elbow(c, d, route = "vh") +
      ggplot2::expand_limits(x = c(-1.5, 4))
  )
})

test_that("variances and covariances are drawn as Beziers and arcs", {
  x <- ob_rectangle(ob_point(c(0, 0, 0), c(3, 0, -3)), width = 1.2, height = 1.2, label = c("x1", "x2", "x3"))
  vis(
    "variances covariances",
    ggdiagram() +
      x +
      ob_variance(x[1], where = "north", label = ".5") +
      ob_covariance(x[2], x[1], label = ".3") +
      ob_covariance(x[3], x[2], arc_bend = 0.4, label = ".2") +
      ob_covariance(x[3], x[1], theta = 60, looseness = 1.5, label = ".1")
  )
})

# Path diagrams ----

skip_if_not_installed("lavaan")

hs <- lavaan::HolzingerSwineford1939

test_that("a factor model is drawn", {
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = hs
  )
  vis("path cfa", ggdiagram(font_size = 14) + ob_path_diagram(fit))
  vis(
    "path cfa errors signif",
    ggdiagram(font_size = 14) +
      ob_path_diagram(fit, residuals = "error", estimates = "est", signif = TRUE)
  )
})

test_that("a hierarchical model is drawn", {
  fit <- lavaan::cfa(
    "g =~ visual + textual + speed\nvisual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
    data = hs
  )
  vis("path hierarchical", ggdiagram(font_size = 14) + ob_path_diagram(fit))
})

test_that("a structural model is drawn, moved, and restyled", {
  fit <- lavaan::sem(
    "ind60 =~ x1 + x2 + x3
     dem60 =~ y1 + y2 + y3 + y4
     dem65 =~ y5 + y6 + y7 + y8
     dem60 ~ ind60
     dem65 ~ ind60 + dem60",
    data = lavaan::PoliticalDemocracy
  )
  dg <- ob_path_diagram(fit, columns = FALSE)
  vis("path sem", ggdiagram(font_size = 14) + dg, text_sized = TRUE)
  moved <- dg |>
    place("ind60", from = "dem60", where = "above", sep = 4) |>
    place("x2", from = "ind60", where = "left", sep = 4) |>
    place("x1", from = "x2", where = "above", sep = 0.3) |>
    place("x3", from = "x2", where = "below", sep = 0.3) |>
    restyle("dem60 ~~ dem60", where = "west") |>
    restyle("ind60 =~ x1", to = "east", color = "firebrick")
  vis("path sem moved restyled", ggdiagram(font_size = 14) + moved)
})

test_that("path models are drawn with covariances, crossings, and middle layers", {
  fit <- lavaan::sem("x4 ~ x1 + x2 + x3\nx7 ~ x4", data = hs)
  vis(
    "path model no residuals",
    ggdiagram(font_size = 14) + ob_path_diagram(fit, residuals = FALSE)
  )
  vis(
    "path model arc covariances",
    ggdiagram(font_size = 14) +
      ob_path_diagram(
        fit,
        residuals = "none",
        covariance = redefault(ob_covariance, arc_bend = 0.6)
      )
  )
  vis(
    text_sized = TRUE,
    "path model crossing",
    ggdiagram(font_size = 14) +
      ob_path_diagram(lavaan::sem("x4 ~ x1\nx7 ~ x1 + x4", data = hs))
  )
  vis(
    "path model middle layer",
    ggdiagram(font_size = 14) +
      ob_path_diagram("y1 ~ .3*x\ny2 ~ .3*x\ny3 ~ .3*x\nz ~ .2*y1 + .2*y2 + .2*y3")
  )
  vis(
    "path model named parameters",
    ggdiagram(font_size = 14) +
      ob_path_diagram("V3 ~ a * V1\nV2 ~ V1\nV4 ~ V1 + V2 + V3\nV2 ~~ V3")
  )
})

test_that("parts of path diagrams are omitted and hidden", {
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6", data = hs)
  dg <- ob_path_diagram(fit)
  vis(
    "path omit",
    ggdiagram(font_size = 14) + omit(dg, c("visual ~~ textual", "x1 ~~ x1"))
  )
  vis(
    "path hidden with NA color",
    ggdiagram(font_size = 14) +
      restyle(dg, "x2 ~~ x2", color = NA, label = character(0))
  )
})

test_that("intercepts are drawn in growth and path models", {
  m <- "i =~ 1*t1 + 1*t2 + 1*t3\ns =~ 0*t1 + 1*t2 + 2*t3\ni ~ 1\ns ~ 1"
  d <- lavaan::simulateData(
    "i =~ 1*t1 + 1*t2 + 1*t3\ns =~ 0*t1 + 1*t2 + 2*t3\ni ~ 5*1\ns ~ .5*1",
    sample.nobs = 200,
    seed = 1
  )
  fit <- lavaan::growth(m, d)
  vis(
    "path growth intercepts",
    ggdiagram(font_size = 14) + ob_path_diagram(fit, estimates = "est")
  )
  vis(
    "path model intercepts",
    ggdiagram(font_size = 14) +
      ob_path_diagram("y ~ .4*x\ny ~ 2*1\nx ~ 1", residuals = "none")
  )
})

# Arrows with one and two heads ----

test_that("bound arrows with one, two, and no heads are all drawn", {
  p <- ob_point(0, 0:2)
  q <- ob_point(3, 0:2)
  arrows <- \(...) bind(c(
    connect(p[1], q[1], ...),
    connect(p[2], q[2], arrow_fins = arrowhead(), ...),
    connect(p[3], q[3], arrow_head = list(), ...)
  ))
  vis("bound arrows", ggdiagram() + arrows() + (arrows(arc_bend = 0.3) + ob_point(4, 0)))
})

# Diagrams from edge lists ----

test_that("graphs are drawn", {
  vis(
    "graph direct",
    ggdiagram() +
      ob_graph(
        data.frame(
          from = c("A", "A", "B", "C", "B"),
          to = c("B", "D", "C", "D", "D")
        )
      )
  )
  vis(
    "graph two-headed",
    ggdiagram() +
      ob_graph(
        data.frame(
          from = c("A", "B", "B", "A", "D"),
          to = c("B", "C", "C", "C", "C"),
          heads = c(1, 1, 2, 2, 2)
        )
      )
  )
  if (rlang::is_installed("dagitty")) {
    dag <- dagitty::dagitty('dag{
      X [exposure, pos="0,0"] Y [outcome, pos="2,0"] M [pos="1,0"]
      U [latent, pos="1,-1"] Z [adjusted, pos="0,1"]
      X -> M -> Y ; X <- U -> Y ; X <- Z -> Y
    }')
    vis("graph from dagitty", ggdiagram() + ob_graph(dag, positions = "dag"))
  }
  loops <- data.frame(
    from = c("A", "A", "A", "B", "C"),
    to = c("B", "C", "A", "B", "C"),
    heads = c(1, 1, 1, 1, 2),
    label = c(NA, NA, "again", NA, NA)
  )
  crossed <- expand.grid(from = c("A", "B", "C"), to = c("X", "Y", "Z"))
  crossed$label <- paste0(crossed$from, crossed$to)
  vis("graph crossed labels", ggdiagram() + ob_graph(crossed))
  vis("graph loops direct", ggdiagram() + ob_graph(loops))
  vis("graph loops elbow", ggdiagram() + ob_graph(loops, route = "elbow", direction = "down"))
  vis(
    "graph elbow",
    ggdiagram() +
      ob_graph(
        data.frame(
          from = c("A", "B", "B", "D"),
          to = c("B", "C", "D", "A"),
          label = c(NA, "Yes", "No", NA)
        ),
        nodes = data.frame(id = "B", type = "decision", fill = "gray90"),
        node = list(
          step = redefault(ob_rectangle, width = 2.5, height = 1),
          decision = redefault(ob_ellipse, a = 1.6, b = 0.9, m1 = 1)
        ),
        direction = "down",
        route = "elbow"
      )
  )
})

test_that("groups", {
  skip_on_cran()
  box <- redefault(ob_rectangle, width = 1.8, height = 0.9)
  a <- box(label = "A", id = "a")
  b <- box(y = -1.8, label = "B", id = "b")
  g <- ob_group(a, b, connect(a, b, resect = 2))
  card <- ob_rectangle(fit = g, fit_sep = 0.4, fill = "gray90", color = NA)
  h <- g
  h@color <- "firebrick"
  h <- place(rotate(h, 30), g, "right", sep = 2)
  u <- place(ob_group(card, rescale(g, 0.7, origin = g@center)), h, "right", sep = 2)
  vis(
    "groups",
    ggdiagram() + g + h + u + connect(g, h, resect = 2) + connect(h, u, resect = 2)
  )
})

test_that("boxes divided into parts, and rectangles with different corners", {
  skip_on_cran()
  b <- ob_parts(
    list(a = "**A**", b = list(b1 = "x", b2 = list("y", "z")), c = "C<br>D"),
    fill = c("gold", NA, "gray90"),
    vertex_radius = 0.2
  )
  s <- ob_parts(c(p = "In", q = "Out"), y = -3, where = "east", vertex_radius = 0.35)
  s["q"]@fill <- "skyblue"
  tab <- ob_rectangle(ob_point(8, -3), width = 2, vertex_radius = c(north = 0.4, southeast = 0.2))
  vis(
    "parts",
    ggdiagram() + b + rotate(nudge(b, 5, 0), 30, origin = ob_point(5, 0)) + s +
      reflect(s, ob_line(xintercept = 2.5)) + tab + connect(s["q"], b["c"], resect = 2)
  )
})

test_that("a multilevel model is drawn", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  vis("path multilevel", ggdiagram(font_size = 14) + ob_path_diagram(fit))
  vis(
    "path multilevel symbols",
    ggdiagram(font_size = 14) +
      ob_path_diagram(fit, estimates = "symbols", residuals = "none")
  )
})

test_that("residuals are drawn in different styles", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem(
    "visual =~ x1 + x2 + x3\nspeed =~ x7 + x8 + x9\nspeed ~ visual\nx2 ~~ x3",
    data = hs
  )
  p <- \(...) ggdiagram(font_size = 14) + ob_path_diagram(fit, ...)
  vis("path residuals lisrel", p(residuals = "lisrel"))
  vis("path residuals amos", p(residuals = "amos", estimates = "est"))
  vis(
    "path residuals loops",
    p(residuals = residual_style("error", name = "e", value_at = "loop"))
  )
})

test_that("groups have diagrams of their own", {
  skip_if_not_installed("lavaan")
  # a table with estimates, so that nothing is fitted
  pt <- data.frame(
    lhs = c("F", "F", "F", "a", "b", "c"),
    op = rep(c("=~", "~~"), each = 3),
    rhs = c("a", "b", "c", "a", "b", "c"),
    group = rep(c("one", "two"), each = 6),
    label = rep(c("p", "", "", "", "", ""), 2),
    est = c(.8, .7, .6, .36, .51, .64, .8, .5, .4, .36, .75, .84)
  )
  p <- \(...) ggdiagram(font_size = 12) + restyle(ob_path_diagram(pt, estimates = "est", ...), "equal", color = "red")
  vis("path groups", p())
  vis("path groups combined", p(groups = "combined"))
})

test_that("moderators point at paths", {
  skip_if_not_installed("lavaan")
  p <- \(m, ...) ggdiagram(font_size = 13) + ob_path_diagram(m, ...)
  both <- "m ~ 1*x + 2*w + 3*x:w\ny ~ 4*m + 5*w + 6*m:w + 7*x"
  vis(
    "path factor moderator",
    p("F1 =~ a1 + a2\nF2 =~ b1 + b2\nF3 =~ c1 + c2\nF3 ~ F1 + F2 + F1:F2")
  )
  # last, because it is skipped where text has other sizes
  vis("path moderators", p(both), text_sized = TRUE)
})

test_that("outlines follow objects", {
  a <- ob_circle(ob_point(0, 0), radius = 0.6)
  b <- ob_rectangle(ob_point(4, 1), width = 1.6, height = 1)
  e <- ob_ellipse(ob_point(2, 3.5), a = 1, b = 0.5)
  x <- ob_circle(ob_point(2, 1.4), radius = 0.4, fill = "gold")
  one <- \(type, dx, ...) {
    lapply(
      list(ob_outline(a, b, e, type = type, avoid = x, ...), a, b, e, x),
      \(o) nudge(o, dx, 0)
    )
  }
  vis(
    "outline",
    ggdiagram() + one("hull", 0) + one("contour", 7, fill = "gray90", color = "gray50"),
    combined = TRUE
  )
})

test_that("path diagrams with feedback loops", {
  skip_if_not_installed("lavaan")
  p <- \(m, ...) ggdiagram(font_size = 13) + ob_path_diagram(m, ...)
  vis(
    "path-loop-reciprocal",
    p("y1 ~ .4*x1 + .3*y2\ny2 ~ .5*x2 + .2*y1\nx1 ~~ .3*x2\ny1 ~~ .2*y2")
  )
  vis("path-loop-three", p("y1 ~ x1 + y3\ny2 ~ x2 + y1\ny3 ~ x3 + y2", residuals = "error"))
  vis("path-loop-every-pair", p("a ~ b + c\nb ~ a + c\nc ~ a + b"))
})

test_that("path diagrams with lists of effects", {
  skip_if_not_installed("lavaan")
  p <- \(m, ...) ggdiagram(font_size = 13) + show_effects(suppressWarnings(ob_path_diagram(m)), ...)
  vis("path-effects-serial", p("
    m1 ~ a1*x + .5*x
    m2 ~ a2*x + .3*x + d*m1 + .4*m1
    y ~ b1*m1 + .4*m1 + b2*m2 + -.3*m2 + c*x + .2*x
    ind1 := a1*b1
    ind2 := a2*b2
    ind3 := a1*d*b2
    total := ind1 + ind2 + ind3 + c
    difference := ind1 - ind2
  "))
  vis("path-effects-above", p("m ~ a*x\ny ~ b*m + c*x\nind := a*b", where = "above", size = 10))
})

test_that("path diagrams with covariances of mediators", {
  skip_if_not_installed("lavaan")
  p <- \(m, ...) ggdiagram(font_size = 13) + ob_path_diagram(m, ...)
  vis("path-mediators-covary", p("m1 ~ .5*x\nm2 ~ -.4*x\ny ~ .4*m1 + -.3*m2 + .2*x\nm1 ~~ .3*m2"))
  vis("path-mediators-covary-three", p(
    "m1 ~ .5*x\nm2 ~ .4*x\nm3 ~ .3*x\ny ~ .4*m1 + .3*m2 + .2*m3 + .1*x\nm1 ~~ .3*m2\nm2 ~~ .2*m3",
    residuals = "none"
  ))
  vis("path-mediators-covary-all", p(
    "m1 ~ -.4*x\nm2 ~ -.3*x\nm3 ~ .2*x\ny ~ .4*m1 + .3*m2 + .1*m3 + .2*x\nm1 ~~ .25*m2 + .07*m3\nm2 ~~ .26*m3"
  ))
})

test_that("paths as wide as intervals", {
  d <- data.frame(
    lhs = c("m", "m", "y", "y", "y"), op = "~", rhs = c("x", "w", "x", "w", "m"),
    est = c(.5, .1, .3, -.2, .4)
  )
  d$std.all <- d$est
  d$std.lower <- d$est - .15
  d$std.upper <- d$est + .15
  dg <- ob_path_diagram(d, residuals = "none", node_sep = 1, layer_sep = 2.6)
  vis("path intervals", ggdiagram(font_size = 14) + show_intervals(dg))
})

test_that("long chains are stairs", {
  dg <- ob_path_diagram("b ~ .6*a\nc ~ .5*b + .2*a\nd ~ .5*c + .2*b\ne ~ .5*d")
  vis("path stairs", ggdiagram(font_size = 14) + dg, text_sized = TRUE)
})

test_that("small structural models are in columns", {
  dg <- ob_path_diagram("
    a =~ .8*a1 + .7*a2
    b =~ .7*b1 + .8*b2
    m =~ .7*m1 + .8*m2
    y =~ .9*y1 + .8*y2
    m ~ .5*a + .3*b
    y ~ .1*a + .4*b + .4*m
    a ~~ .4*b
  ")
  vis("path columns", ggdiagram(font_size = 12) + dg)
})

test_that("models are compared in one layout", {
  dg <- ob_path_diagram(
    list(Partial = "m ~ .5*x\ny ~ .3*m + .2*x", Full = "m ~ .5*x\ny ~ .4*m"),
    residuals = "none"
  )
  vis("path models", ggdiagram(font_size = 14) + restyle(dg, "differing", color = "firebrick"))
})

test_that("two-level path diagrams", {
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("
    level: 1
      m ~ .4*x
      y ~ .5*m + .2*x
    level: 2
      m ~ .3*x + .2*w
      y ~ .6*m + .1*x
  ")
  vis("path levels", ggdiagram(font_size = 14) + dg)
  slope <- ob_path_diagram("
    level: 1
      y ~ rv('s')*x + z
      x ~~ z
    level: 2
      y ~ w
      s ~ w
      y ~~ s
  ")
  vis("path random slope", ggdiagram(font_size = 14) + slope)
})

test_that("path diagrams with composites", {
  skip_on_cran()
  dg <- ob_path_diagram("
    C <~ .4*x1 + .5*x2 + .3*x3
    F =~ .8*y1 + .7*y2 + .6*y3
    F ~ .5*C
  ", composite = redefault(ob_composite, fill = "gray90"))
  vis("path composite", ggdiagram(font_size = 14) + dg)
})
