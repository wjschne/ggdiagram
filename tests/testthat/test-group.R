# ob_group(): several shapes that act as one

box <- redefault(ob_rectangle, width = 1.8, height = 0.9)
nurse <- box(id = "nurse", label = "Nurse")
doctor <- box(id = "doctor", y = -1.8, label = "Doctor")
g <- ob_group(nurse, doctor, connect(nurse, doctor), id = "clinic")
xy <- \(p) c(p@x, p@y)

test_that("a group has the box around its members", {
  expect_equal(xy(g@center), c(0, -0.9))
  expect_equal(c(g@width, g@height), c(1.8, 2.7))
  expect_equal(xy(g@northeast), c(0.9, 0.45))
  expect_equal(xy(g@south), c(0, -2.25))
  expect_equal(ob_group(nurse, fit_sep = 0.5)@width, 2.8)
  # a label counts as its center
  l <- ob_group(ob_label("a", center = ob_point(1, 1)))
  expect_equal(c(l@width, l@height), c(0, 0))
  expect_equal(xy(ob_group(l, ob_circle())@center), c(0, 0))
  # nested, and as something to fit a shape around
  expect_equal(ob_group(g, ob_circle(x = 4))@width, 5.9)
  expect_equal(ob_rectangle(fit = g, fit_sep = 0)@height, 2.7)
  # lists of members are flattened
  expect_length(ob_group(list(nurse, list(doctor)), NULL)@members, 2)
  expect_length(ob_group(bind(nurse, ob_circle()))@members, 2)
})

test_that("a group moves, turns, and changes size as one", {
  skip_on_cran()
  expect_equal(xy(nudge(g, 1, 2)@center), c(1, 1.1))
  expect_equal(xy(nudge(g, y = 1)["doctor"]@center), c(0, -0.8))
  expect_equal(xy(nudge(g, ob_point(1, 2))@center), c(1, 1.1))
  h <- g
  h@center <- ob_point(10, 10)
  expect_equal(xy(h["nurse"]@center), c(10, 10.9))

  r <- rotate(g, 30, origin = g@center)
  expect_equal(c(r@width, r@height), c(1.8, 2.7))
  expect_equal(xy(r@center), xy(g@center))
  expect_equal(r@angle@degree, 30)
  expect_gt(r@bounding_box@width, 1.9)
  r@angle <- 0
  expect_equal(xy(r["nurse"]@center), c(0, 0))

  s <- rescale(ob_group(nurse, fit_sep = 0.5), 2)
  expect_equal(c(s@width, s@height), c(5.6, 3.8))
  for (m in list(ob_line(slope = 2, intercept = 1), ob_point(0, 0))) {
    f <- reflect(rotate(g, 30), mirror = m)
    expect_equal(c(f@width, f@height), c(1.8, 2.7))
  }
  expect_equal(stretch(g, x_scale = 2)@width, 3.6)
  # styles of the result
  expect_equal(nudge(g, 1, 0, fill = "red")["nurse"]@fill, "red")
  expect_equal(rotate(g, 9, fill = "red")["nurse"]@fill, "red")
})

test_that("a group is placed and connected by its frame", {
  skip_on_cran()
  h <- place(g, ob_circle(x = 5), "right", sep = 1)
  expect_equal(xy(h@west), c(7, 0))
  expect_equal(h["nurse"]@center@y - h["doctor"]@center@y, 1.8)
  expect_equal(place(ob_circle(), g, "right", sep = 1)@center@x, 2.9)
  expect_equal(place(g, g, "right", sep = 2)@west@x, 2.9)

  s <- connect(g, place(g, g, "right", sep = 2))
  expect_equal(c(s@p1@x, s@p2@x), c(0.9, 2.9))
  expect_s7_class(
    connect(ob_circle(x = 5, y = 5), g, route = "hv"),
    ob_path
  )

  # a member that fills the box is the frame
  cloud <- ob_cloud(width = 5, height = 5)
  expect_s7_class(ob_group(nurse, cloud)@frame, ob_cloud)
  expect_s7_class(ob_group(nurse, cloud, fit_sep = 0.1)@frame, ob_rectangle)
  # a pale card does not give the arrow its color
  card <- ob_rectangle(fit = g, fit_sep = 0.4, fill = "gray95", color = NA)
  s <- connect(ob_group(card, g), ob_point(9, -0.9))
  expect_equal(s@p1@x, 1.3)
  expect_equal(s@color, "black")
})

test_that("members are read and replaced by id or position", {
  expect_equal(g["doctor"]@label@label, "Doctor")
  expect_equal(g[c("nurse", "doctor")]@length, 2)
  expect_length(g[-1], 2)
  v <- ob_group(ob_circle(x = 1:3, id = c("a", "b", "c")))
  expect_equal(v["b"]@center@x, 2)
  v["b"] <- ob_rectangle(id = "b")
  expect_s7_class(v["b"], ob_rectangle)
  expect_equal(v["c"]@center@x, 3)

  n <- ob_group(ob_group(g), ob_circle(x = 5))
  n["doctor"]@fill <- "red"
  expect_equal(n["doctor"]@fill, "red")
  h <- g
  h[c("nurse", "doctor")]@fill <- c("red", "blue")
  expect_equal(h["doctor"]@fill, "blue")
  h[1] <- ob_circle(radius = 2)
  expect_equal(h@width, 4)
  expect_length(unbind(g), 3)
})

test_that("styles given to ob_group() are defaults, and styles set later are not", {
  cn <- connect(nurse, doctor)
  z <- ob_group(
    nurse,
    box(fill = "red", color = "blue"),
    cn,
    fill = "pink",
    colour = "gray40"
  )
  expect_equal(c(z[1]@fill, z[2]@fill), c("pink", "red"))
  expect_equal(c(z[1]@color, z[2]@color, z[3]@color), c("gray40", "blue", "gray40"))
  expect_equal(z@fill, c("pink", "red"))
  z@color <- "green"
  expect_equal(z@color, "green")
  expect_equal(z[3]@color, "green")
  z@style <- ob_style(linewidth = 2)
  expect_equal(z@style@linewidth, 2)
  expect_equal(
    ob_group(ob_circle(), style = ob_style(fill = "red"), fill = "blue")@fill,
    "blue"
  )
  expect_warning(ob_group(ob_circle(), flil = "red"), "flil")

  # open curves and text without a box are not filled
  z <- ob_group(
    connect(nurse, box(x = 5), arc_bend = 0.3),
    ob_label("a", fill = NA),
    ob_wedge(end = 90),
    fill = "red"
  )
  z@fill <- "blue"
  expect_equal(c(z[1]@fill, z[2]@fill, z[3]@fill), c(NA, NA, "blue"))
})

test_that("groups stay whole in lists and in bind()", {
  b <- bind(ob_circle(id = "a"), g, ob_circle(id = "b"), ob_group(doctor))
  expect_length(b, 3)
  expect_equal(b[[1]]@length, 2)
  expect_s7_class(b["clinic"], ob_group)
  expect_s7_class(bind(list(g)), ob_group)
  expect_equal(bind(g, g, fill = "red")[[2]]["nurse"]@fill, "red")
  b["clinic"] <- nudge(g, 1, 0)
  expect_equal(b["clinic"]@center@x, 1)
})

test_that("groups draw their members in order", {
  skip_on_cran()
  p <- ggdiagram() + ob_group(ob_circle(), nurse, ob_circle(x = 3))
  expect_equal(
    vapply(as.geom(g), inherits, NA, "LayerInstance"),
    rep(TRUE, length(as.geom(g)))
  )
  d <- ggplot2::ggplot_build(p)@data
  expect_gt(max(d[[length(d)]]$x), 3.9)
  expect_length((ggdiagram() + ob_group())@layers, 0)
  expect_output(print(g), "<ob_group> clinic\n \\[1\\] ob_rectangle \\(nurse\\)")
})

test_that("errors about groups say what to do", {
  expect_error(ob_group("a"), "takes shapes, connectors, labels")
  expect_error(g["zz"], "no member")
  expect_error(g[9], "3 members")
  expect_error(ob_group()@center, "without members")
  expect_error(nudge(g, 1:2, 0), "one distance")
  expect_error(ob_group(nurse, fit_sep = 1:2), "single finite number")
  expect_error({
    h <- g
    h@center <- 3
  }, "must be one")
})
