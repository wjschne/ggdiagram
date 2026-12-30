library(testthat)
library(ggdiagram)

# construction ----
test_that("ob_style construction: empty default", {
  s <- ob_style()
  # All properties are empty by default
  expect_equal(length(s@color),     0)
  expect_equal(length(s@fill),      0)
  expect_equal(length(s@alpha),     0)
  expect_equal(length(s@linewidth), 0)
  expect_equal(length(s@linetype),  0)
  expect_equal(length(s@hjust),     0)
  expect_equal(length(s@vjust),     0)
  expect_true(S7::S7_inherits(s, ob_style))
})

test_that("ob_style construction: scalar properties", {
  # numeric properties
  s <- ob_style(alpha = 0.5, linewidth = 2, linetype = 2, n = 100)
  expect_equal(s@alpha,     0.5)
  expect_equal(s@linewidth, 2)
  expect_equal(s@linetype,  2)
  expect_equal(s@n,         100)

  # character properties
  s2 <- ob_style(color = "red", fill = "blue", family = "serif", fontface = "bold")
  expect_equal(s2@color,    "red")
  expect_equal(s2@fill,     "blue")
  expect_equal(s2@family,   "serif")
  expect_equal(s2@fontface, "bold")

  # logical property
  s3 <- ob_style(straight = TRUE)
  expect_equal(s3@straight, TRUE)

  # justification
  s4 <- ob_style(hjust = 0.5, vjust = 0)
  expect_equal(s4@hjust, 0.5)
  expect_equal(s4@vjust, 0)

  # nudge
  s5 <- ob_style(nudge_x = 0.1, nudge_y = -0.2)
  expect_equal(s5@nudge_x,  0.1)
  expect_equal(s5@nudge_y, -0.2)

  # stroke
  s6 <- ob_style(stroke = 0.5, stroke_color = "black", stroke_width = 0.25)
  expect_equal(s6@stroke,       0.5)
  expect_equal(s6@stroke_color, "black")
  expect_equal(s6@stroke_width, 0.25)
})

test_that("ob_style construction: edge cases", {
  # a linetype of NA is kept (in ggplot2 it draws no line); a linewidth of
  # NA is dropped, leaving the default
  expect_identical(ob_style(linetype = NA)@linetype, NA_character_)
  expect_length(ob_style(linewidth = NA)@linewidth, 0)
  # angles are stored in degrees
  expect_identical(ob_style(angle = degree(45))@angle, 45)
  # one margin is used on all four sides
  expect_identical(ob_style(label.padding = 5)@label.padding, class_margin(c(5, 5, 5, 5)))
  expect_identical(ob_style(label.margin = 3)@label.margin, class_margin(c(3, 3, 3, 3)))
  deltoid <- arrowheadr::arrow_head_deltoid()
  expect_identical(ob_style(arrow_fins = deltoid)@arrow_fins, class_arrowhead(deltoid))
  expect_identical(ob_style(arrow_mid  = deltoid)@arrow_mid, class_arrowhead(deltoid))
})

# colour aliases ----
test_that("ob_style colour aliases", {
  # British spelling aliases map to their canonical properties
  expect_equal(ob_style(colour = "red")@color,              "red")
  expect_equal(ob_style(label.colour = "navy")@label.color, "navy")
  expect_equal(ob_style(text.colour  = "grey")@text.color,  "grey")
  expect_equal(ob_style(stroke_colour = "black")@stroke_color, "black")

  # canonical spelling is unchanged
  expect_equal(ob_style(color = "green")@color, "green")
})

# + merge operator ----
test_that("ob_style + merge: e2 property wins over e1", {
  s1 <- ob_style(color = "red")
  s2 <- ob_style(color = "blue")
  expect_equal((s1 + s2)@color, "blue")
})

test_that("ob_style + merge: non-overlapping properties combined", {
  result <- ob_style(color = "red") + ob_style(fill = "blue")
  expect_equal(result@color, "red")
  expect_equal(result@fill,  "blue")
  # identical to constructing with both at once
  expect_identical(result, ob_style(color = "red", fill = "blue"))
})

test_that("ob_style + merge: empty right side preserves left", {
  s <- ob_style(color = "red", linewidth = 2)
  expect_equal((s + ob_style())@color,     "red")
  expect_equal((s + ob_style())@linewidth, 2)
})

test_that("ob_style + merge: empty left side returns right", {
  s <- ob_style(color = "red")
  expect_equal((ob_style() + s)@color, "red")
})

test_that("ob_style + merge: multiple properties, right side wins for shared", {
  s1 <- ob_style(color = "red",  linewidth = 1, fill = "white")
  s2 <- ob_style(color = "blue", fill = "green")
  r  <- s1 + s2
  expect_equal(r@color,     "blue")   # e2 wins
  expect_equal(r@linewidth, 1)        # only in e1, preserved
  expect_equal(r@fill,      "green")  # e2 wins
})

test_that("ob_style + identity with S7::class_missing and non-style", {
  s <- ob_style(color = "red")
  expect_identical(`+`(s, S7::class_missing), s)
  expect_identical(`+`(S7::class_missing, s), s)
  # adding non-style scalar returns style unchanged
  expect_identical(`+`(s, 3), s)
  expect_identical(`+`(3, s), s)
})

# polar_just ----
test_that("ob_style polar_just constructor computes hjust/vjust", {
  tol <- 1e-10

  # east (0°): hjust = -0.1, vjust = 0.5
  s_east <- ob_style(polar_just = 0)
  expect_equal(s_east@hjust, -0.1, tolerance = tol)
  expect_equal(s_east@vjust,  0.5, tolerance = tol)

  # north (90°): hjust = 0.5, vjust = -0.1
  s_north <- ob_style(polar_just = 90)
  expect_equal(s_north@hjust, 0.5,  tolerance = tol)
  expect_equal(s_north@vjust, -0.1, tolerance = tol)

  # west (180°): hjust = 1.1, vjust = 0.5
  s_west <- ob_style(polar_just = 180)
  expect_equal(s_west@hjust, 1.1, tolerance = tol)
  expect_equal(s_west@vjust, 0.5, tolerance = tol)

  # south (270°): hjust = 0.5, vjust = 1.1
  s_south <- ob_style(polar_just = 270)
  expect_equal(s_south@hjust, 0.5, tolerance = tol)
  expect_equal(s_south@vjust, 1.1, tolerance = tol)

  # polar_just is not stored
  expect_equal(length(s_east@polar_just), 0)

  # ob_angle input works the same way as numeric degrees
  s_deg <- ob_style(polar_just = degree(0))
  expect_equal(s_deg@hjust, -0.1, tolerance = tol)

  # angle character
  s_deg_character <- ob_style(angle = "south")
  expect_equal(s_deg_character@angle, 270)

  # ob_polar input (explicit multiplier)
  # just = 0.5 + r * cos(theta + pi) / 2, and the same with sin for vjust
  s_polar <- ob_style(polar_just = ob_polar(theta = degree(45), r = 3))
  expect_equal(s_polar@hjust, 0.5 - 3 * sqrt(2) / 4)
  expect_equal(s_polar@vjust, 0.5 - 3 * sqrt(2) / 4)
  # an angle alone uses r = 1.2
  s_angle <- ob_style(polar_just = degree(45))
  expect_equal(s_angle@hjust, 0.5 - 1.2 * sqrt(2) / 4)
  # polar_just itself is not stored
  expect_length(s_polar@polar_just, 0)
})

test_that("ob_style polar_just setter computes hjust/vjust", {
  tol <- 1e-10
  s <- ob_style()

  s@polar_just <- degree(0)    # east
  expect_equal(s@hjust, -0.1, tolerance = tol)
  expect_equal(s@vjust,  0.5, tolerance = tol)

  s@polar_just <- 90           # north (numeric degrees)
  expect_equal(s@hjust, 0.5,  tolerance = tol)
  expect_equal(s@vjust, -0.1, tolerance = tol)

  s@polar_just <- ob_point(1, 0)  # east via ob_point (r=1 → multiplier=1)
  expect_equal(s@hjust, 0,   tolerance = tol)  # multiplier 1, not 1.2
  expect_equal(s@vjust, 0.5, tolerance = tol)
})

# polar2just ----
test_that("polar2just dispatch types agree", {
  tol <- 1e-10

  # numeric (radians)
  h_num <- polar2just(0, 1.2, "h")
  expect_equal(h_num, -0.1, tolerance = tol)

  # ob_angle
  h_ang <- polar2just(degree(0), 1.2, "h")
  expect_equal(h_ang, h_num, tolerance = tol)

  # character compass direction
  h_chr <- polar2just("east", 1.2, "h")
  expect_equal(h_chr, h_num, tolerance = tol)

  # ob_point: multiplier comes from @r
  h_pt <- polar2just(ob_point(1.2, 0), axis = "h")  # r=1.2
  expect_equal(h_pt, h_num, tolerance = tol)

  # ob_polar: multiplier comes from @r
  h_pol <- polar2just(ob_polar(theta = degree(0), r = 1.2), axis = "h")
  expect_equal(h_pol, h_num, tolerance = tol)

  # cardinal directions
  expect_equal(polar2just(degree(90),  1.2, "v"), -0.1, tolerance = tol)
  expect_equal(polar2just(degree(180), 1.2, "h"),  1.1, tolerance = tol)
  expect_equal(polar2just(degree(270), 1.2, "v"),  1.1, tolerance = tol)
})

# get_tibble ----
test_that("ob_style get_tibble", {
  # empty style → 0-column tibble
  expect_equal(ncol(get_tibble(ob_style())), 0)

  # single property
  t1 <- get_tibble(ob_style(color = "red"))
  expect_equal(t1$color, "red")
  expect_false("fill" %in% names(t1))

  # multiple properties
  t2 <- get_tibble(ob_style(color = "red", fill = "blue", linewidth = 2))
  expect_true(all(c("color", "fill", "linewidth") %in% names(t2)))
  expect_equal(t2$color,     "red")
  expect_equal(t2$fill,      "blue")
  expect_equal(t2$linewidth, 2)

  # vectorised: 2-row tibble
  t3 <- get_tibble(ob_style(color = c("red", "blue")))
  expect_equal(nrow(t3), 2)
  expect_equal(t3$color, c("red", "blue"))
})

# [ subsetting ----
test_that("ob_style [ subsetting", {
  s <- ob_style(color = c("red", "green", "blue"))
  expect_equal(s[1]@color, "red")
  expect_equal(s[2]@color, "green")
  expect_equal(s[3]@color, "blue")
  expect_identical(s[2], ob_style(color = "green"))
})

# print ----
test_that("ob_style print", {
  expect_output(print(ob_style(color = "red")), '@ color: chr "red"', fixed = TRUE)
  # an empty style prints only its header
  out <- paste(capture.output(print(ob_style())), collapse = "\n")
  expect_match(out, "<ggdiagram::ob_style>", fixed = TRUE)
  expect_false(grepl("@", out, fixed = TRUE))
})

# data2shape round-trip ----
test_that("ob_style data2shape round-trip", {
  s <- ob_style(color = "red", fill = "blue", linewidth = 2)
  d <- get_tibble(s)
  s2 <- data2shape(d, ob_style)
  expect_true(S7::S7_inherits(s2, ob_style))
  expect_equal(s2@color,     "red")
  expect_equal(s2@fill,      "blue")
  expect_equal(s2@linewidth, 2)
})

# applied to shapes ----
test_that("ob_style applied to shapes via style argument", {
  my_style <- ob_style(fill = "red", color = "navy", linewidth = 2)

  c1 <- ob_circle(style = my_style)
  expect_equal(c1@fill,      "red")
  expect_equal(c1@color,     "navy")
  expect_equal(c1@linewidth, 2)

  e1 <- ob_ellipse(a = 2, b = 1, style = my_style)
  expect_equal(e1@fill,  "red")
  expect_equal(e1@color, "navy")

  r1 <- ob_rectangle(width = 3, height = 2, style = my_style)
  expect_equal(r1@fill,  "red")
  expect_equal(r1@color, "navy")
})

test_that("ob_style @style setter on shapes", {
  c1 <- ob_circle()
  c1@style <- ob_style(fill = "green", alpha = 0.7)
  expect_equal(c1@fill,  "green")
  expect_equal(c1@alpha, 0.7)

  # merging: existing properties not in new style are preserved
  c2 <- ob_circle(color = "red")
  c2@style <- ob_style(fill = "blue")
  expect_equal(c2@fill,  "blue")
  expect_equal(c2@color, "red")
})

test_that("supplied arguments win over style, and style wins over defaults", {
  s <- ob_style(color = "blue", arrowhead_length = 12, n = 5)
  p0 <- ob_point(0, 0)
  p1 <- ob_point(1, 1)
  # a supplied argument beats the style in every kind of object
  expect_equal(ob_segment(p0, p1, color = "red", style = s)@color, "red")
  expect_equal(ob_arc(end = 90, color = "red", style = s)@color, "red")
  expect_equal(ob_circle(color = "red", style = s)@color, "red")
  expect_equal(ob_label("a", color = "red", style = s)@color, "red")
  expect_equal(ob_path(ob_point(0:1, 0:1), color = "red", style = s)@color, "red")
  expect_equal(ob_rectangle(color = "red", style = s)@color, "red")
  # without the argument, the style is used
  expect_equal(ob_segment(p0, p1, style = s)@color, "blue")
  # a default is not a supplied argument: the style beats it
  expect_equal(ob_arc(end = 90, style = s)@n, 5)
  expect_equal(ob_bezier(ob_point(c(0, 1, 2), c(0, 1, 0)), style = s)@n, 5)
  expect_equal(ob_segment(p0, p1, style = s)@arrowhead_length, 12)
  expect_equal(ob_arc(end = 90)@n, 360)
  expect_equal(ob_segment(p0, p1)@arrowhead_length, 7)
  # defaults set with redefault() also yield to the style
  expect_equal(ob_wedge(end = 90, style = ob_style(color = "red"))@color, "red")
  red_circle <- redefault(ob_circle, color = "red")
  expect_equal(red_circle()@color, "red")
  expect_equal(red_circle(style = ob_style(color = "blue"))@color, "blue")
  # geometry arguments named like style properties are not moved
  expect_equal(ob_ngon(n = 5)@n, 5)
  expect_equal(ob_ellipse(angle = 30)@angle@degree, 30)
})

test_that("redefault() takes margins and other list styles as defaults", {
  # a ggplot2 margin is a unit, but label.padding and label.margin are lists
  m <- ggplot2::margin(t = 3, r = 2, b = 0, l = 2, unit = "pt")
  padded <- redefault(ob_label, label.padding = m)
  expect_equal(as.numeric(padded("a")@label.padding[[1]][[1]]), c(3, 2, 0, 2))
  expect_equal(padded("a")@label.padding, ob_label("a", label.padding = m)@label.padding)
  spaced <- redefault(ob_label, label.margin = ggplot2::margin(4, 4, 4, 4, "pt"))
  expect_equal(as.numeric(spaced("a")@label.margin[[1]][[1]]), c(4, 4, 4, 4))
  # an argument wins over the default, and so does a style (ARG-2a)
  m9 <- ggplot2::margin(9, 9, 9, 9, "pt")
  expect_equal(as.numeric(padded("a", label.padding = m9)@label.padding[[1]][[1]]), rep(9, 4))
  expect_equal(
    as.numeric(padded("a", style = ob_style(label.padding = m9))@label.padding[[1]][[1]]),
    rep(9, 4)
  )
  # redefault of a redefault, as in the articles
  padded_left <- redefault(padded, hjust = 0)
  expect_equal(as.numeric(padded_left("a")@label.padding[[1]][[1]]), c(3, 2, 0, 2))
  expect_equal(padded_left("a")@hjust, 0)
  # a gradient (also a list style) given as a default
  red_blue <- redefault(ob_path, gradient = c("red", "blue"))
  expect_equal(unlist(red_blue(ob_point(0:2, 0))@gradient), c("red", "blue"))
})

test_that("connect, ob_variance, and ob_covariance let style beat their defaults", {
  skip_on_cran()
  s <- ob_style(arrowhead_length = 12, resect = 1)
  p0 <- ob_point(0, 0)
  p1 <- ob_point(2, 1)
  expect_equal(connect(p0, p1, style = s)@arrowhead_length, 12)
  expect_equal(connect(p0, p1, arc_bend = 0.5, style = s)@arrowhead_length, 12)
  expect_equal(
    connect(p0, p1, from_offset = ob_polar(degree(90), 1), style = s)@arrowhead_length,
    12
  )
  expect_equal(
    connect(p0, p1, arc_bend = 0.5, arrowhead_length = 3, style = s)@arrowhead_length,
    3
  )
  expect_equal(connect(p0, p1)@arrowhead_length, 7)
  expect_equal(connect(ob_circle(), ob_circle(x = 3), style = s)@arrowhead_length, 12)

  v <- ob_variance(ob_circle(), style = ob_style(arrowhead_length = 12, linewidth = 2))
  expect_equal(v@arrowhead_length, 12)
  expect_equal(v@linewidth, 2)
  v0 <- ob_variance(ob_circle())
  expect_equal(v0@arrowhead_length, 7)
  expect_equal(v0@linewidth, 0.5)
  expect_equal(v0@resect, 2)
  expect_equal(ob_variance(ob_circle(), resect = 1, style = s)@resect, 1)

  cv <- ob_covariance(ob_circle(), ob_circle(x = 3), style = s)
  expect_equal(cv@arrowhead_length, 12)
  expect_equal(cv@resect, 1)
  cv0 <- ob_covariance(ob_circle(), ob_circle(x = 3))
  expect_equal(cv0@arrowhead_length, 7)
  expect_identical(cv0@arrow_fins, cv0@arrow_head)
  expect_equal(ob_covariance(ob_point(), ob_point(3, 0), style = s)@resect, 1)
})

test_that("segments default to black unless color is set to NA", {
  p0 <- ob_point(0, 0)
  p1 <- ob_point(1, 1)
  expect_equal(ob_segment(ob_point(0, 0, color = NA), p1)@color, "black")
  expect_equal(ob_segment(p0, p1, style = ob_style(color = NA))@color, "black")
  expect_true(is.na(ob_segment(p0, p1, color = NA)@color))
  expect_true(is.na(redefault(ob_segment, color = NA)(p0, p1)@color))
})

test_that("unknown arguments are ignored with a warning naming them", {
  # a renamed argument (vertex_radius) used to vanish without a trace
  expect_warning(
    r <- ob_rectangle(width = 2, height = 1, radius = grid::unit(5, "mm")),
    class = "ggdiagram_unknown_style"
  )
  expect_equal(length(r@vertex_radius), 0)
  w <- tryCatch(
    ob_rectangle(width = 2, height = 1, radius = 1),
    warning = function(w) conditionMessage(w)
  )
  expect_match(w, "radius", fixed = TRUE)
  expect_match(w, "ob_rectangle()", fixed = TRUE)
  # presets and ob_style() itself name themselves; several names in one warning
  expect_match(
    tryCatch(ob_observed(m3 = 2), warning = function(w) conditionMessage(w)),
    "ob_observed()", fixed = TRUE
  )
  w2 <- tryCatch(ob_style(foo = 1, bar = 2), warning = function(w) conditionMessage(w))
  expect_match(w2, "foo", fixed = TRUE)
  expect_match(w2, "bar", fixed = TRUE)
  expect_match(w2, "ob_style()", fixed = TRUE)
  # connectors pass their dots on, so they warn too
  expect_warning(
    connect(ob_point(0, 0), ob_point(1, 1), resectt = 1),
    class = "ggdiagram_unknown_style"
  )
})

test_that("known arguments, other spellings, data columns, and geom parameters do not warn", {
  expect_no_warning(s <- ob_style(colour = "red", label.colour = "blue"))
  expect_equal(c(s@color, s@label.color), c("red", "blue"))
  expect_no_warning(ob_circle(color = "red", linewidth = 2))
  # connectors with offsets and bends
  expect_no_warning(connect(ob_point(0, 0), ob_point(1, 1), from_offset = ob_point(0, 0.1)))
  expect_no_warning(connect(ob_circle(), ob_circle(ob_point(3, 0)), arc_bend = 0.5))
  # extra columns in data are dropped quietly
  d <- tibble::tibble(x = 1:2, y = 0, group = 1:2, my_variable = c("a", "b"))
  expect_no_warning(p <- data2shape(d, ob_point))
  expect_equal(p@x, c(1, 2))
  # bind() and [ rebuild objects from their tibbles
  pg <- ob_polygon(list(ob_point(c(0, 1, 0), c(0, 0, 1)), ob_point(c(2, 3, 2), c(0, 0, 1))))
  expect_no_warning(bind(c(pg[1], pg[2])))
  expect_no_warning(bind(c(ob_circle(), ob_circle(ob_point(2, 0)))))
  # as.geom() also takes ggplot2 geom parameters
  expect_no_warning(as.geom(ob_circle(), show.legend = FALSE))
})

test_that("a number set as @angle is degrees and survives [<- (ARG-4)", {
  skip_on_cran()
  for (make in list(ob_ellipse, ob_rectangle, ob_circle)) {
    x <- make(x = 1:3, id = c("a", "b", "c"))
    if (!S7::prop_exists(x, "angle")) next
    one <- x["b"]
    one@angle <- 45
    expect_true(S7::S7_inherits(one@angle, ob_angle))
    expect_equal(one@angle@degree, 45)
    x["b"] <- one
    expect_equal(x@angle@degree, c(0, 45, 0))
  }
  r <- ob_reuleaux(n = 3)
  r@angle <- 30
  expect_equal(r@angle@degree, 30)
  fit <- lavaan::cfa("F =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  dg <- restyle(ob_path_diagram(fit), "observed", angle = c(10, 20, 30))
  expect_equal(dg@observed@angle@degree, c(10, 20, 30))
})

test_that("a label color left unset beside set colors gets the default, not none (ARG-2b)", {
  skip_on_cran()
  # labels on Bezier curves, paths, and arcs were drawn from their raw
  # tibble, so an unset color was NA, and the text vanished
  lab <- \(col = NULL) if (is.null(col)) ob_label("a") else ob_label("a", color = col)
  b <- bind(c(
    ob_bezier(ob_point(c(0, 1, 2), c(0, 1, 0)), label = lab("red")),
    ob_bezier(ob_point(c(0, 1, 2), c(1, 2, 1)), label = lab())
  ))
  pa <- bind(c(
    ob_path(ob_point(c(0, 1, 2), c(0, 1, 0)), label = lab("red")),
    ob_path(ob_point(c(0, 1, 2), c(1, 2, 1)), label = lab())
  ))
  ar <- bind(c(
    ob_arc(end = 90, label = lab("red")),
    ob_arc(x = 3, end = 90, label = lab())
  ))
  # the text colors of the label layers (sloped labels have a row for each
  # point of their curve)
  label_colors <- function(obj) {
    layers <- Filter(\(l) inherits(l, "LayerInstance"), unlist(as.geom(obj)))
    unlist(lapply(layers, \(l) {
      if ("label" %in% names(l$data)) {
        unique(l$data[[intersect(c("textcolour", "colour", "color"), names(l$data))[1]]])
      }
    }))
  }
  for (obj in list(b, pa, ar)) {
    expect_equal(label_colors(obj), c("red", "black"))
  }
})

test_that("a fill left unset beside set fills is unfilled, not black (ARG-2b)", {
  for (o in list(
    ob_ellipse(ob_point(1:2, 0)),
    ob_circle(ob_point(1:2, 0)),
    ob_point(1:2, 0),
    ob_rectangle(ob_point(1:2, 0))
  )) {
    o[2]@fill <- "red"
    f <- unique(get_tibble_defaults(o)$fill)
    expect_true(all(is.na(f) | f == "red"), label = class(o)[1])
    expect_true("red" %in% f)
  }
})

test_that("[ and unbind() choose and split the named styles of a style", {
  r <- ob_style(
    id = c("a", "b", "c"),
    fill = c("red", "green", "blue"),
    linewidth = 1,
    shade = list(c("red", "white"), c("blue", "white"), c("gray", "white"))
  )
  b <- r["b"]
  expect_equal(b@id, "b")
  expect_equal(b@fill, "green")
  # a value for all is kept whole
  expect_equal(b@linewidth, 1)
  expect_equal(r[2]@fill, "green")
  expect_equal(r[c("a", "c")]@fill, c("red", "blue"))
  expect_length(r[c("a", "c")]@shade, 2)
  u <- unbind(r)
  expect_length(u, 3)
  expect_equal(vapply(u, \(s) s@fill, character(1)), c("red", "green", "blue"))
  expect_equal(vapply(u, \(s) s@id, character(1)), c("a", "b", "c"))
  # usable as the style of a shape
  expect_equal(ob_circle(style = r["c"])@fill, "blue")
  expect_error(r["z"], "no objects")
  expect_error(r[5], "positions must be")
  # without ids, [ takes rows of the table, as bind() needs
  expect_equal(ob_style(fill = "red")[1]@fill, "red")
  expect_error(unbind(ob_style(fill = "red")), "must have an")
})


test_that("styles and points made from the template match those S7 makes", {
  # colors (prop_color()) are stored straight from plain text in the copied
  # template (fast_new()); point arithmetic merges styles directly
  # (point_style_under()). Each must give what S7's setters give.
  clear <- function() {
    for (k in grep("^template_", ls(.ggd_cache), value = TRUE)) {
      rm(list = k, envir = .ggd_cache)
    }
  }
  cc <- class_color(c("red", "blue"))
  makers <- list(
    \() ob_style(color = "red", fill = NA, label.color = NA, text.color = "gray20"),
    \() ob_style(color = c(a = "red"), stroke_color = "black"),
    \() ob_style(color = cc),
    \() ob_style(colour = "green"),
    \() ob_point(1:2, 0, color = cc, fill = "gold"),
    \() ob_point(1, 0, color = NA) - ob_point(2:3, 1, fill = c(a = "blue", b = "gold"), size = 3),
    \() midpoint(ob_point(0, 0, color = "red", alpha = 0.5), ob_point(2, 2, shape = 21), position = 0.3),
    \() ob_label("a", color = "red", fill = NA, label.color = "black"),
    \() ob_segment(ob_point(0, 0), ob_point(1, 1), color = "red", label = "s")
  )
  for (m in makers) {
    clear()
    by_s7 <- m()
    expect_identical(m(), by_s7)
  }
  # a class_color is not plain text, so it goes through the setter
  expect_identical(ob_style(color = cc)@color, c(cc@color))
})

test_that("points without style take the fast path and match the full one", {
  # style_with_defaults() gives the kept empty style when nothing is set, and
  # ob_point() then skips making styles; what it makes must not change
  no_defaults <- function(alpha = numeric(0), style = S7::class_missing) style_with_defaults(style, pt_styles)
  expect_identical(no_defaults(), empty_style())
  full <- function(...) ob_point(..., style = ob_style(alpha = numeric(0)), colour = character(0))
  for (args in list(
    list(1, 2),
    list(1:3, 0, color = "red"),
    list(1:2, 0, alpha = c(0.2, 0.5), shape = 21, size = 3, id = c("a", "b")),
    list(1, 1:4, fill = c("red", NA, "blue", "gold")),
    list(1:2, 0, color = class_color(c("red", "blue")))
  )) {
    expect_equal(do.call(ob_point, args), suppressWarnings(do.call(full, args)), ignore_attr = "_S7_class")
  }
})

test_that("class_margin() returns a plain list of margins as it is", {
  m <- class_margin(ggplot2::margin(1, 1, 1, 1, "pt"))
  expect_identical(class_margin(list(m, m)), list(m, m))
  expect_identical(class_margin(list(a = m)), list(a = m))
  expect_identical(class_margin(list(ggplot2::margin(2, 2, 2, 2))), list(class_margin(ggplot2::margin(2, 2, 2, 2))))
})

test_that("shapes that are not given a fill have none, and an outline", {
  skip_on_cran()
  drawn <- function(o) {
    d <- ggplot2::ggplot_build(ggdiagram() + o)@data[[1]]
    list(fill = unique(as.character(d$fill)), color = unique(as.character(d$colour)))
  }
  makers <- list(
    ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_intercept, ob_star,
    ob_reuleaux, ob_trapezoid, ob_cylinder, ob_cloud, ob_callout, ob_block_arrow,
    \(...) ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), ...),
    \(...) ob_wedge(end = 120, ...), \(...) ob_circular_segment(end = 120, ...)
  )
  for (f in makers) {
    expect_identical(drawn(f()), list(fill = NA_character_, color = "black"))
    expect_identical(drawn(f(fill = NA)), list(fill = NA_character_, color = "black"))
    expect_identical(drawn(f(color = "red")), list(fill = NA_character_, color = "red"))
    expect_identical(drawn(f(fill = "gold"))$fill, "gold")
    # the label can be read
    expect_equal(nrow(check_diagram(ggdiagram() + f(label = "a"), ignore = "text_fit")), 0)
  }
  # these have no outline when they have a fill or a shade
  for (f in makers[c(4:6, 13:15)]) {
    expect_identical(drawn(f(fill = "gold"))$color, NA_character_)
    expect_identical(drawn(f(shade = shade_linear(c("white", "gold"))))$color, NA_character_)
  }
  # beside others with a fill
  expect_identical(
    drawn(bind(ob_ngon(fill = "gold"), ob_ngon(ob_point(3, 0)))),
    list(fill = c("gold", NA), color = c(NA, "black"))
  )
})
