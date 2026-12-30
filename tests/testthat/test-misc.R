library(testthat)
library(ggdiagram)

test_that(desc = "polarjust", {
  # justification is (1 - cos(angle)) / 2: left (0) to the east, centered
  # (0.5) to the north and south, right (1) to the west
  expect_equal(polar2just(degree(0), multiplier = 1), 0)
  expect_equal(polar2just(degree(45), multiplier = 1), (1 - cos(pi / 4)) / 2)
  expect_equal(polar2just(degree(90), multiplier = 1), 0.5)
  expect_equal(polar2just(degree(180), multiplier = 1), 1)
  # the multiplier stretches it around 0.5
  expect_equal(polar2just(degree(0), multiplier = 1.2, axis = "h"), -0.1)
})


test_that(desc = "class_margin", {
  expect_identical(
    ggdiagram:::class_margin(list(grid::unit(1, "pt"))),
    list(ggdiagram:::class_margin(grid::unit(1, "pt")))
  )
  expect_identical(
    ggdiagram:::class_margin(1),
    ggdiagram:::class_margin(grid::unit(1, "pt"))
  )
  expect_identical(
    ggdiagram:::class_margin(3),
    ggdiagram:::class_margin(ggplot2::margin(3, 3, 3, 3))
  )
  expect_identical(
    ggdiagram:::class_margin(c(1, 2, 1, 2)),
    class_margin(grid::unit(1:2, "pt"))
  )
  expect_identical(
    ggdiagram:::class_margin(c(1, 2, 3, 4)),
    ggdiagram:::class_margin(grid::unit(1:4, "pt"))
  )
  expect_error(
    ggdiagram:::class_margin(grid::unit(1:5, "pt")),
    "Margins must have 1, 2, or 4 elements, not 5\\."
  )
  expect_error(
    ggdiagram:::class_margin("3"),
    "Margins must be a <margin>, <unit>, or <numeric> object"
  )
  expect_length(
    ggdiagram:::class_margin(list(
      ggdiagram:::class_margin(1),
      ggdiagram:::class_margin(1)
    )),
    2L
  )
})

test_that(desc = "class_arrowhead", {
  m1 <- matrix(1:6, ncol = 2)
  m2 <- matrix(1:8, ncol = 2)
  expect_identical(
    ggdiagram:::class_arrowhead(ggdiagram:::class_arrowhead(m1)),
    ggdiagram:::class_arrowhead(m1)
  )
  expect_identical(
    ggdiagram:::class_arrowhead(list(m1, m2)),
    list(ggdiagram:::class_arrowhead(m1), ggdiagram:::class_arrowhead(m2))
  )
  expect_error(
    ggdiagram:::class_arrowhead(1),
    "Arrowheads must be a 2-column numeric matrix\\."
  )
  expect_error(
    ggdiagram:::class_arrowhead(matrix(1)),
    "Arrowheads must be a 2-column numeric matrix\\."
  )
  # set_default_arrowhead() changes the arrowhead that connect() uses, and
  # with no matrix restores the package's default
  default_matrix <- unclass(arrowhead())[[1]]
  m <- matrix(c(1, 0, 0, 1), nrow = 2, byrow = TRUE)
  old <- set_default_arrowhead(m)
  expect_equal(unclass(old)[[1]], default_matrix)
  expect_equal(unclass(arrowhead())[[1]], m)
  expect_equal(unclass(connect(ob_point(), ob_point(1, 0))@arrow_head[[1]])[[1]], m)
  set_default_arrowhead()
  expect_equal(unclass(arrowhead())[[1]], default_matrix)
})

test_that("set_default_arrowhead_length() sets the default size of arrowheads", {
  skip_on_cran()
  expect_equal(arrowhead_length(), 7)
  old <- set_default_arrowhead_length(5)
  on.exit(set_default_arrowhead_length(old))
  expect_equal(old, 7)
  expect_equal(arrowhead_length(), 5)
  c1 <- ob_circle()
  c2 <- ob_circle(ob_point(3, 0))
  expect_equal(ob_segment(ob_point(), ob_point(1, 0))@arrowhead_length, 5)
  expect_equal(connect(c1, c2)@arrowhead_length, 5)
  expect_equal(connect(c1, c2, arc_bend = 0.3)@arrowhead_length, 5)
  expect_equal(ob_variance(c1)@arrowhead_length, 5)
  expect_equal(ob_covariance(c1, c2)@arrowhead_length, 5)
  expect_equal(ob_path(ob_point(c(0, 1, 2), c(0, 1, 0)))@arrowhead_length, 5)
  expect_equal(ob_bezier(ob_point(c(0, 1, 2), c(0, 1, 0)))@arrowhead_length, 5)
  expect_equal(ob_arc(ob_point(), start = 0, end = 90)@arrowhead_length, 5)
  # an argument and a style still win over it
  expect_equal(connect(c1, c2, arrowhead_length = 9)@arrowhead_length, 9)
  expect_equal(connect(c1, c2, style = ob_style(arrowhead_length = 4))@arrowhead_length, 4)
  expect_equal(ob_variance(c1, style = ob_style(arrowhead_length = 4))@arrowhead_length, 4)
  # objects keep the size they were made with
  s <- connect(c1, c2)
  set_default_arrowhead_length(6)
  expect_equal(s@arrowhead_length, 5)
  # a unit is accepted; NULL restores 7
  set_default_arrowhead_length(grid::unit(3, "mm"))
  expect_true(grid::is.unit(arrowhead_length()))
  expect_true(grid::is.unit(connect(c1, c2)@arrowhead_length))
  set_default_arrowhead_length()
  expect_equal(arrowhead_length(), 7)
  expect_error(set_default_arrowhead_length(-1), "positive number")
  expect_error(set_default_arrowhead_length(c(1, 2)), "positive number")
  expect_error(set_default_arrowhead_length("a"), "positive number")
  expect_error(set_default_arrowhead_length(NA_real_), "positive number")
})


test_that(desc = "assign_data", {
  p <- ob_point(1, c(2, 2.4))
  p2 <- ob_point(1, 2.4)
  expect_identical(p[2]@y, p2@y)
  expect_identical(ob_circle(center = p)[2], ob_circle(p2))
  expect_identical(ob_circle(center = p)[2]@center, ob_circle(p2)@center)
})

test_that(desc = "distances", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(3, 4)
  l1 <- ob_line(slope = 1, intercept = 1)
  c1 <- ob_circle()
  c2 <- ob_circle(center = ob_point(2, 0))
  c3 <- ob_circle(center = ob_point(0.5, 0))
  expect_identical(distance(p1, p2), 5)
  expect_identical(distance(p2), 5)
  expect_identical(distance(l1, p2), 0)
  expect_identical(distance(c1, p1), 1)
  expect_identical(distance(c1, c3), 0)
})

# str ----

test_that("str names each object's class", {
  pts3 <- ob_point(c(0, 1, 2), c(0, 2, 0))
  objs <- list(
    ob_point = ob_point(),
    ob_line = ob_line(),
    ob_circle = ob_circle(),
    ob_ellipse = ob_ellipse(),
    ob_rectangle = ob_rectangle(),
    ob_segment = ob_segment(ob_point(0, 1:3)),
    ob_arc = ob_arc(start = 0, end = 90, radius = 1, label = "A"),
    ob_bezier = ob_bezier(pts3),
    ob_path = ob_path(pts3),
    ob_polygon = ob_polygon(pts3),
    ob_ngon = ob_ngon(),
    ob_reuleaux = ob_reuleaux()
  )
  for (cl in names(objs)) {
    expect_output(str(objs[[cl]]), paste0("<ggdiagram::", cl, ">"))
  }
  expect_output(str(ob_circle(radius = 2)), "@ radius: num 2")
})

test_that("str works on lists that hold ggdiagram objects", {
  # before, the str() methods did not take `...`, so str() of a list
  # failed (e.g., the arrowheads of a connector)
  objs <- list(
    arrowhead(), ob_point(), ob_circle(), ob_segment(ob_point(0, 1:2)),
    ob_label("a"), degree(45), class_color("red"), ob_style(color = "red"),
    ob_shape_list(list(ob_point(), ob_circle()))
  )
  for (o in objs) {
    expect_output(str(list(o)), "List of 1")
  }
  expect_output(str(connect(ob_point(), ob_point(1, 0))@arrow_head), "List of 1")
})

# bind ----
test_that("bind", {
  # length 0 point bound should be length 0
  p0 <- ob_point(double(0), double(0))
  expect_identical(bind(c(p0))@length, 0L)

  # length 0 point bound to length 1 point should be length 1
  p1 <- ob_point(1, 1)
  expect_identical(bind(c(p0, p1))@length, 1L)
  expect_identical(length(unbind(bind(c(p0, p1)))), 1L)
  expect_identical(length(unbind(ob_shape_list(c(p1, ob_circle())))), 2L)
  expect_identical(length(bind((c(p1, ob_circle())))), 2L)

  # map_ob
  p2 <- map2_ob(ob_circle(), degree(c(0, 60)), \(cc, dd) {
    cc@point_at(dd)
  })
  expect_identical(p2@length, 2L)
})

# ob_shape_list ----
test_that("ob_shape_list subsets by position and by id", {
  segs <- ob_segment(
    ob_point(0:2, 0),
    ob_point(0:2, 1),
    id = c("a", "b", "c")
  )
  arc <- ob_arc(radius = 2, start = 0, end = 90, id = "d")
  pt <- ob_point(5, 5, id = "e")
  sl <- ob_shape_list(list(segs, arc, pt))
  # an id of one shape inside an object of several
  b <- sl["b"]
  expect_true(S7::S7_inherits(b, ob_segment))
  expect_equal(b@id, "b")
  expect_equal(b@p1@x, 1)
  expect_true(S7::S7_inherits(sl["d"], ob_arc))
  # ids of one class are bound together, in the order asked for
  ca <- sl[c("c", "a")]
  expect_true(S7::S7_inherits(ca, ob_segment))
  expect_equal(ca@id, c("c", "a"))
  # ids of several classes stay a shape list, in that order
  mixed <- sl[c("d", "a", "e")]
  expect_true(S7::S7_inherits(mixed, ob_shape_list))
  expect_equal(vapply(mixed, \(o) o@id, character(1)), c("d", "a", "e"))
  # positions choose objects
  expect_equal(sl[1], segs)
  expect_true(S7::S7_inherits(sl[2:3], ob_shape_list))
  expect_length(sl[2:3], 2)
  expect_true(S7::S7_inherits(sl[-1], ob_shape_list))
  expect_equal(sl[c(FALSE, TRUE, FALSE)], arc)
  expect_length(sl[0], 0)
  # objects with no ids can still be chosen by position
  expect_equal(ob_shape_list(list(ob_point(), ob_circle()))[2], ob_circle())
  expect_error(sl["z"], "no objects with an")
  expect_error(sl[4], "Can't subset")
})

test_that("ob_shape_list", {
  sl0 <- ob_shape_list(list(ob_point(), ob_circle()))
  expect_length(sl0, 2)
  expect_true(S7::S7_inherits(sl0[[2]], ob_circle))
  expect_error(
    ob_shape_list(list(3)),
    "All objects must be ggdiagram objects that can be converted to geoms."
  )
  sl <- ob_shape_list(list(ob_point(), ob_circle()))
  # one tibble per object
  tl <- get_tibble(sl)
  expect_length(tl, 2)
  expect_equal(c(tl[[2]]$x, tl[[2]]$y, tl[[2]]$r), c(0, 0, 1))
  expect_length(
    bind(ob_shape_list(list(ob_point(), ob_point(1, 1), ob_circle()))),
    2L
  )
  # a plain list of objects gives one tibble, with a row per object
  expect_equal(nrow(get_tibble(list(ob_point(), ob_circle()))), 2L)

  # one layer per object
  expect_length(as.geom(sl), 2)
  expect_length(ggplot2::ggplot_build(ggplot2::ggplot() + sl)$data, 2)

  # Binding a uniform shape list is now ob_point (before, this check could
  # not fail: the class was passed as expect_true()'s message)
  expect_true(
    S7::S7_inherits(bind(ob_shape_list(list(ob_point(), ob_point()))), ob_point)
  )

  # map_ob with shape list

  sl <- map_ob(sl, \(x) {
    S7::set_props(x, color = "blue")
  })
  sl <- map2_ob(sl, sl, \(x, y) {
    S7::set_props(x, color = "blue")
  })

  expect_identical(sl$ob_point@color, "blue")
})

test_that("ob_array", {
  expect_error(
    ob_array(ob_circle(x = 0, y = 1:2), k = 3),
    "`ob_array\\(\\)` needs a shape of length 1, not 2\\."
  )
  # anchor = "south": the bottom of the array is at the original center
  a1 <- ob_array(
    ob_circle(x = 0, y = 1, label = "a"),
    k = 3,
    anchor = "south"
  )
  expect_equal(a1@center@x, c(-3, 0, 3))
  expect_equal(a1@center@y, c(2, 2, 2))
  # a label is numbered
  expect_equal(a1@label@label, subscript("a", 1:3))
  # labels can be given, as text or as an ob_label, and go at the centers
  a2 <- ob_array(
    ob_circle(x = 0, y = 1),
    k = 3,
    anchor = "south",
    label = c("a", "b", "c")
  )
  expect_equal(a2@label@label, c("a", "b", "c"))
  expect_equal(a2@label@center@x, c(-3, 0, 3))
  a3 <- ob_array(
    ob_circle(x = 0, y = 1),
    k = 3,
    anchor = "south",
    label = ob_label(letters[1:3])
  )
  expect_equal(a3@label@label, c("a", "b", "c"))
  expect_equal(a3@label@center@x, c(-3, 0, 3))
})

# cardinalpoint ----
test_that("cardinalpoint", {
  expect_identical(ggdiagram:::cardinalpoint("south"), 270)
  expect_error(
    ggdiagram:::cardinalpoint("a"),
    "\"a\" is not a named position\\."
  )
})

# helpers ----
test_that("helpers", {
  # some but not all of a property is missing. Fill with default.
  expect_identical(
    ggdiagram:::get_tibble_defaults_helper(
      ob_point(1:2, 2, alpha = c(.5, NA_integer_)),
      default_style = ob_style(alpha = 1)
    )[, "alpha", drop = TRUE],
    c(0.5, 1.0)
  )

  expect_identical(subscript("a"), "a<sub>1</sub>")
  expect_identical(subscript("a", output = "latex"), "a_{1}")
  expect_identical(superscript("a", output = "markdown"), "a<sup>1</sup>")
  expect_identical(superscript("a", output = "latex"), "a^{1}")
  expect_identical(signs_centered(-1), "\u22121\u2007")

  expect_identical(round_probability(NA_real_, digits = 2, max_digits = 5), "")

  expect_identical(round_probability(0.0002, digits = 2, max_digits = 3), "0")
  expect_identical(
    round_probability(0, digits = 2, max_digits = 3, round_zero_one = FALSE),
    ".000"
  )
  expect_identical(
    round_probability(1, phantom_text = "+"),
    "1<span style='color: white'>+</span>"
  )

  expect_identical(ggdiagram:::.simpleCap("aa"), "Aa")
  expect_identical(ggdiagram:::.between(1, 0, 2), TRUE)

  g <- ggdiagram()
  expect_true(inherits(g, "ggplot"))
  # shapes at the edge are not clipped
  expect_equal(g$coordinates$clip, "off")
  expect_identical(get_depth("X", "X =~ X1 + X2"), 2L)
  expect_identical(get_depth("X", lavaan::cfa("X =~ X1 + X2")), 2L)
  expect_error(
    get_depth("X", data.frame(x = 2)),
    "`model` must be a lavaan fit object"
  )
  expect_error(
    get_depth("X", "X =~ X1 + X2\nX1 =~ X"),
    "Reached the maximum depth \\(20\\)"
  )
  # max_depth is passed on to the recursion (it was fixed at 20)
  expect_error(
    get_depth("X", "X =~ X1 + X2\nX1 =~ X", max_depth = 5),
    "Reached the maximum depth \\(5\\)",
    class = "rlang_error"
  )
  expect_identical(
    get_depth(c("X", "X1"), "X =~ X1 + X2\nX1 =~ Y"),
    c(3L, 2L)
  )
})


test_that("unique", {
  p <- ob_point()
  expect_identical(unique(bind(c(p, p))), p)
  c1 <- ob_circle(label = "a")
  expect_identical(unique(bind(c(c1, c1))), c1)
  c2 <- ob_circle(label = NA_character_)
  expect_length(unique(bind(c(c2, c2))), 1L)
})

test_that("lead and lag cycle", {
  expect_identical(lead_cycle(1:3), c(2L, 3L, 1L))
  expect_identical(lag_cycle(1:3), c(3L, 1L, 2L))

  # too short to cycle
  expect_identical(lead_cycle(1), 1)
  expect_identical(lead_cycle(integer(0)), integer(0))
  expect_identical(lag_cycle(1), 1)
  expect_identical(lag_cycle(integer(0)), integer(0))

  # n too high
  expect_error(
    lead_cycle(1:2, n = 2),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )
  expect_error(
    lag_cycle(1:2, n = 2),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )

  # n non-integer
  expect_error(
    lead_cycle(1:2, n = 2.1),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )
  expect_error(
    lag_cycle(1:2, n = 2.1),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )

  # n negative
  expect_error(
    lead_cycle(1:2, n = -1),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )
  expect_error(
    lag_cycle(1:2, n = -1),
    "`n` must be a positive integer less than the length of `x` \\(2\\)\\."
  )
})

test_that("bind() and [ keep label_sloped, and unlabeled parts draw no labels", {
  s <- ob_segment(ob_point(0, 0), ob_point(1, 0), label = "a", label_sloped = FALSE)
  expect_false(bind(list(s, s))@label_sloped)
  expect_false(s[1]@label_sloped)
  mixed <- bind(list(s, ob_segment(ob_point(0, 1), ob_point(1, 1), label = "b", label_sloped = TRUE)))
  expect_equal(mixed@label_sloped, c(FALSE, TRUE))
  expect_true(mixed[2]@label_sloped)
  v <- ob_variance(ob_circle(), label = ob_label("a"))
  expect_false(bind(list(v, v))@label_sloped)
  a <- ob_arc(end = 90, label = "a", label_sloped = TRUE)
  expect_true(a[1]@label_sloped)
  # labeled and unlabeled segments bound together: no NA labels drawn
  u <- bind(list(s, ob_segment(ob_point(0, 1), ob_point(1, 1))))
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + u))
  expect_length(as.geom(ob_label(NA)), 0)
})

test_that("bind() and [ keep colors set to none apart from unset ones", {
  none <- ob_circle(color = NA)
  red <- ob_circle(x = 3, color = "red")
  unset <- ob_circle(x = 6)
  b <- bind(c(none, red, unset))
  # none is drawn as transparent, and unset with the default
  expect_identical(b@color, c("transparent", "red", NA))
  d <- get_tibble_defaults(b)
  expect_identical(d$color, c("transparent", "red", "black"))
  # a slice of an unset color is unset, and of none is none again
  expect_length(b[3]@color, 0)
  expect_identical(b[1]@color, NA_character_)
  expect_identical(b[2:3]@color, c("red", NA))
  # none and unset only
  expect_identical(bind(c(none, unset))@color, c("transparent", NA))
  expect_identical(
    get_tibble_defaults(bind(c(none, unset)))$color,
    c("transparent", "black")
  )
  # all none stays NA
  expect_identical(bind(c(none, ob_circle(x = 2, color = NA)))@color, c(NA_character_, NA))
  # an unset color in a vector stays unset when sliced
  m <- ob_circle(x = 1:3, color = c("red", NA, "blue"))
  expect_length(m[2]@color, 0)
  # an unfilled rectangle (NA by default) bound with a filled one
  r <- bind(c(ob_rectangle(), ob_rectangle(x = 3, fill = "blue")))
  expect_identical(r@fill, c("transparent", "blue"))
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + b + r))
})

test_that("[<- keeps colors set to none apart from unset ones", {
  # a slice of transparent parts is none (NA); put back, it stays apart
  # from the other parts, which are unset
  x <- ob_circle(x = 1:3, id = c("a", "b", "c"))
  x["b"]@color <- "transparent"
  x["c"]@color <- "transparent"
  x[c("b", "c")]@linewidth <- 2
  expect_identical(x@color, c(NA, "transparent", "transparent"))
  expect_identical(get_tibble_defaults(x)$color, c("black", "transparent", "transparent"))
  # set to none in one part of an object with no color set
  y <- ob_circle(x = 1:2, id = c("a", "b"))
  y["a"] <- ob_circle(x = 1, color = NA, id = "a")
  expect_identical(y@color, c("transparent", NA))
  # none in every part stays NA
  z <- ob_circle(x = 1:2, color = NA, id = c("a", "b"))
  z["a"] <- ob_circle(x = 1, color = NA, id = "a")
  expect_identical(z@color, c(NA_character_, NA))
  # replacing every part with none is none
  w <- ob_circle(x = 1:2, color = "red")
  w[1:2] <- ob_circle(x = 1:2, color = NA)
  expect_identical(w@color, c(NA_character_, NA))
  # labels and points too
  l <- ob_label(c("a", "b"), center = ob_point(1:2, 0), color = "red", id = c("a", "b"))
  l["a"] <- ob_label("a", center = ob_point(1, 0), color = NA, id = "a")
  expect_identical(l@color, c("transparent", "red"))
  p <- ob_point(1:2, 0, color = "red", id = c("a", "b"))
  p["a"] <- ob_point(1, 0, color = NA, id = "a")
  expect_identical(p@color, c("transparent", "red"))
})

test_that("replace_greek_text() replaces whole names of Greek letters", {
  skip_on_cran()
  expect_equal(
    replace_greek_text(c("eta1", "eta_1", "etaX", "theta", "Beta", "epsilon", "Epsilon", "upsilon")),
    c("η1", "η_1", "ηX", "θ", "Β", "ε", "Ε", "υ")
  )
  # names inside longer words are left alone
  words <- c("Capitals", "Stimulus", "Continue", "Alphabet", "Reading", "Pizza", "Mutual")
  expect_equal(replace_greek_text(words), words)
  # several in one string, with markdown and the variant forms
  expect_equal(replace_greek_text("alpha + beta_2*x"), "α + β_2*x")
  expect_equal(replace_greek_text(c("varepsilon", "varphi", "Omega")), c("ϵ", "ϕ", "Ω"))
  expect_equal(replace_greek_text("alpha + Sigma", italic = TRUE), "*α* + *Σ*")
  # NA and empty input
  expect_equal(replace_greek_text(c("psi", NA)), c("ψ", NA))
  expect_equal(replace_greek_text(character(0)), character(0))
  expect_error(replace_greek_text(1), "character vector")
  expect_error(replace_greek_text("a", italic = NA), "TRUE")
  # as the labels of a path diagram
  dg <- ob_path_diagram("eta_1 =~ y_1 + y_2", labels = replace_greek_text)
  expect_equal(dg@latent@label@label, "η_1")
})

test_that("replace_subscript_text() makes subscripts of digits and short letters", {
  skip_on_cran()
  expect_equal(
    replace_subscript_text(c("x_1", "x_12", "y_ij", "y_t", "X1_2")),
    c("x<sub>1</sub>", "x<sub>12</sub>", "y<sub>ij</sub>", "y<sub>t</sub>", "X1<sub>2</sub>")
  )
  # words joined by the separator, and several separators, are left alone
  kept <- c("reading_speed", "grade_4_score", "x_1_2", "x_", "_1", "x<sub>1</sub>", "x1")
  expect_equal(replace_subscript_text(kept), kept)
  # several in one string
  expect_equal(
    replace_subscript_text("y_1 = b_0 + b_1 * x_1"),
    "y<sub>1</sub> = b<sub>0</sub> + b<sub>1</sub> * x<sub>1</sub>"
  )
  # separators that are special in regular expressions, and LaTeX
  expect_equal(replace_subscript_text(c("x.1", "x_1"), sep = "."), c("x<sub>1</sub>", "x_1"))
  expect_equal(replace_subscript_text("x-12", sep = "-"), "x<sub>12</sub>")
  expect_equal(replace_subscript_text("x_12", output = "latex"), "x_{12}")
  # a wider pattern
  expect_equal(replace_subscript_text("x_abc", pattern = "[[:alnum:]]+"), "x<sub>abc</sub>")
  # Greek letters, and NA
  expect_equal(
    replace_subscript_text(replace_greek_text(c("eta_1", NA))),
    c("η<sub>1</sub>", NA)
  )
  expect_error(replace_subscript_text(1), "character vector")
  expect_error(replace_subscript_text("x", sep = ""), "sep")
  expect_error(replace_subscript_text("x", output = "html"), "output")
  dg <- ob_path_diagram("eta_1 =~ y_1 + y_2", labels = \(x) replace_subscript_text(replace_greek_text(x)))
  expect_equal(dg@latent@label@label, "η<sub>1</sub>")
  expect_equal(sort(dg@observed@label@label), c("y<sub>1</sub>", "y<sub>2</sub>"))
})

test_that("arrows too short for their arrowheads get smaller heads, or a warning", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  withr::local_options(rlib_warning_verbosity = "verbose")
  # draws `obj` on a 4 x 4 in device where 1 unit is 1 in; returns whether
  # any arrow was drawn
  draw <- function(obj) {
    p <- suppressMessages(ggdiagram() + obj +
      ggplot2::coord_equal(xlim = c(-2, 2), ylim = c(-2, 2), expand = FALSE))
    f <- withr::local_tempfile(fileext = ".svg")
    svglite::svglite(f, width = 4, height = 4)
    tryCatch(print(p), finally = grDevices::dev.off())
    grepl("<path", paste(readLines(f, warn = FALSE), collapse = ""))
  }
  short <- "too short for"
  tiny <- connect(ob_point(0, 0), ob_point(0.1, 0))
  # heads are made smaller so the arrow is drawn
  expect_no_warning(expect_true(draw(tiny)))
  expect_no_warning(expect_true(draw(
    connect(ob_point(0, 0), ob_point(0.1, 0), gradient = c("red", "blue"))
  )))
  # a gap (resect) at each end that leaves no room is still left out
  expect_warning(draw(ob_covariance(ob_point(0, 0), ob_point(0.1, 0))), short)
  # without shrinking, short arrows are left out with a warning
  withr::with_options(list(ggdiagram.shrink_arrowheads = FALSE), {
    expect_warning(expect_false(draw(tiny)), "1 arrow is too short")
    expect_no_warning(draw(connect(ob_point(0, 0), ob_point(1, 0))))
    expect_warning(
      draw(connect(ob_point(c(0, 0), c(0, 1)), ob_point(c(0.1, 0.1), c(0, 1)))),
      "2 arrows are too short"
    )
    # curves are cut in a straight line from their ends, as ggarrow does
    expect_warning(
      draw(ob_variance(ob_circle(radius = 0.1), theta = 30, looseness = 0.8)),
      short
    )
    expect_no_warning(draw(ob_variance(ob_circle(radius = 0.5))))
    # forced arrows are drawn, so there is nothing to warn about
    expect_no_warning(draw(connect(ob_point(0, 0), ob_point(0.1, 0), force_arrow = TRUE)))
    # a smaller arrowhead fits
    expect_no_warning(draw(connect(ob_point(0, 0), ob_point(0.1, 0), arrowhead_length = 1)))
  })
})

test_that("line_used_up() follows ggarrow's straight-line resection", {
  x <- c(0, 5, 10)
  y <- c(0, 0, 0)
  expect_false(line_used_up(x, y, start = 4, end = 4))
  expect_true(line_used_up(x, y, start = 6, end = 6))
  expect_true(line_used_up(x, y, start = 0, end = 11))
  expect_false(line_used_up(x, y, start = 0, end = 0))
  # a loop whose ends are close: the far point keeps it until the cut
  # reaches it
  x <- c(0, 0, 5, 10, 10)
  y <- c(0, 5, 8, 5, 0)
  expect_false(line_used_up(x, y, start = 5, end = 5))
  expect_true(line_used_up(x, y, start = 0, end = 12))
  expect_true(line_used_up(0, 0, 0, 0))
})

test_that("shapes in an ob_shape_list are replaced by id or position", {
  l <- ob_shape_list(list(
    ob_circle(ob_point(0:1, 0), id = c("a", "b")),
    ob_rectangle(id = "c")
  ))
  l["b"]@fill <- "red"
  expect_equal(length(l), 2L)
  expect_equal(l["b"]@fill, "red")
  expect_equal(l["a"]@fill, character(0))
  # a shape of another class splits the object it was in, in its place
  l["a"] <- ob_ellipse(id = "a")
  ids <- vapply(S7::S7_data(l), \(o) o@id, character(1))
  expect_equal(ids, c("a", "b", "c"))
  expect_true(S7::S7_inherits(l["a"], ob_ellipse))
  l[3] <- ob_circle(id = "d")
  expect_equal(l[3]@id, "d")
  expect_error(l["z"] <- ob_circle(), "no objects with an")
})

test_that("a linetype set on some circles or ellipses leaves the others solid", {
  for (f in list(ob_circle, ob_ellipse)) {
    o <- f(ob_point(c(0, 5), 0), id = c("a", "b"))
    o["a"]@linetype <- "dashed"
    d <- ggplot2::layer_data(ggdiagram() + o, 1)
    expect_equal(unique(d$linetype), c("dashed", "solid"))
  }
})

test_that("bind() joins arrows with a head at one end and at both", {
  p <- ob_point(0, 0)
  q <- ob_point(3, 0)
  h <- arrowhead()
  makers <- list(
    \(...) connect(p, q, ...),
    \(...) connect(p, q, arc_bend = 0.5, ...),
    \(...) connect(p, q + ob_point(0, 1), route = "hv", ...)
  )
  # the head at the start, as numbers
  fins <- \(o) as.vector(unlist(o@arrow_fins))
  none <- as.vector(ggarrow::arrow_head_minimal(90))
  for (f in makers) {
    o <- bind(c(f(id = "one"), f(arrow_fins = h, id = "two")))
    expect_equal(o@length, 2L)
    # a head that cannot be seen (drawn in test-visual.R)
    expect_equal(fins(o["one"]), none)
    expect_equal(fins(o["two"]), as.vector(unlist(h)))
  }
  # and together, as two arrows
  o <- bind(c(connect(p, q), connect(p, q + 1, arrow_fins = h)))
  layers <- ggplot2::ggplot_build(ggdiagram() + o)@data
  expect_equal(sum(vapply(layers, nrow, integer(1))), 2)
})

test_that("round_probability() handles missing, small, and large values", {
  expect_identical(
    round_probability(c(NA, 0.01, 0.2, 0, 1), digits = 2),
    c("", ".010", ".20", "0", "1")
  )
  expect_identical(round_probability(NA), NA_character_)
  expect_identical(round_probability(numeric(0), digits = 2), character(0))
  # as many digits as asked for, also for powers of 10 and after rounding up
  expect_identical(
    round_probability(c(0.1, 0.01, 0.0996), digits = 2),
    c(".10", ".010", ".10")
  )
  expect_identical(round_probability(c(0.1, 0.01, 0.2), digits = 1), c(".1", ".01", ".2"))
  expect_identical(
    round_probability(c(0.992, 0.9997, 0.9998, 0.9999), digits = 2),
    c(".992", ".9997", ".9998", ".9999")
  )
  expect_identical(round_probability(c(0.992, 0.996), digits = 1), c(".99", ".996"))
  # beyond 1
  expect_identical(
    round_probability(c(1.05, -1.05, Inf), digits = 2),
    c("1.05", "\u22121.05", "Inf")
  )
  expect_identical(
    round_probability(c(0, 1), digits = 2, round_zero_one = FALSE),
    c(".00", "1.00")
  )
  # a 0 with no decimals is kept
  expect_identical(round_probability(c(0.4, 0.6), accuracy = 1), c("0", "1"))
  expect_identical(
    round_probability(0.2, max_digits = 0, round_zero_one = FALSE),
    "0"
  )
  expect_identical(
    round_probability(c(NA, 0.5), phantom_text = "*"),
    c(NA, ".50<span style='color: white'>*</span>")
  )
  m <- matrix(c(0.1, 0.2, 0.3, 0.4), 2)
  expect_identical(dim(round_probability(m, digits = 2)), c(2L, 2L))
  expect_error(round_probability("a"), "numeric")
  expect_error(round_probability(0.5, digits = 0), "whole number")
})

test_that("round_probability() shows the digits asked for", {
  p <- c(seq(0.001, 0.99, 0.001), 10^-(1:8))
  for (d in 2:4) {
    out <- round_probability(p, digits = d)
    expect_true(all(nchar(sub("^\\.0*", "", out)) == d))
    expect_equal(as.numeric(out), p, tolerance = 0.5 * 10^(1 - d))
  }
})

test_that("signs_centered() pads only numbers shown with a minus sign", {
  expect_identical(signs_centered(c(NA, -1, 1)), c(NA, "\u22121\u2007", "1"))
  expect_identical(signs_centered(NA), NA_character_)
  expect_identical(signs_centered(-0.001, accuracy = 0.01), "0.00")
  expect_identical(signs_centered(numeric(0)), character(0))
})

test_that("text helpers write out large numbers and keep empty input empty", {
  expect_identical(subscript("x", 1e5), "x<sub>100000</sub>")
  expect_identical(superscript("x", 1e6, output = "latex"), "x^{1000000}")
  expect_identical(subscript("x", c(0.1 + 0.2, NA)), c("x<sub>0.3</sub>", "x<sub>NA</sub>"))
  expect_identical(subscript(character(0)), character(0))
  expect_identical(superscript(character(0)), character(0))
  expect_identical(latex_color(character(0), "red"), character(0))
  expect_identical(ob_label(1e5, ob_point(0, 0))@label, "100000")
})

test_that("replace_greek_text() leaves words with accented letters alone", {
  words <- c("pi\u00f1a", "mu\u00f1eca", "\u00e9pi", "e\u0301pi")
  expect_identical(replace_greek_text(words), words)
})

test_that("labels on curved connectors are at their position between the edges", {
  skip_on_cran()
  a <- ob_circle(radius = 1)
  b <- ob_ellipse(center = ob_point(8, 1), a = 2.5, b = 0.6)
  p <- ob_point(8, 1)
  for (position in c(0, 0.2, 0.5, 0.8)) {
    label <- ob_label("x", position = position)
    level <- redefault(connect, label = label, label_sloped = FALSE)
    connectors <- list(
      level(a, b, arc_bend = 0.6),
      level(a, b, arc_bend = -0.6),
      level(a, p, arc_bend = 0.6),
      level(p, a, arc_bend = 0.6),
      level(a, b, from_offset = "north", to_offset = "north")
    )
    for (o in connectors) {
      expect_equal(o@label@center@xy, midpoint(o, position = position)@xy, tolerance = 1e-6)
    }
  }
  # several at once, each with its own position
  o <- connect(
    a,
    ob_circle(center = ob_point(c(6, 6), c(3, -3)), radius = c(1, 2)),
    label = ob_label(c("x", "y"), position = c(0.2, 0.7)),
    label_sloped = FALSE,
    arc_bend = 0.5
  )
  expect_equal(o@label@center[2]@xy, midpoint(o[2], position = 0.7)@xy, tolerance = 1e-6)
  # a center set by hand stays
  o <- connect(a, b, arc_bend = 0.6, label = ob_label("x", center = ob_point(3, 3)))
  expect_equal(o@label@center@xy, cbind(x = 3, y = 3), ignore_attr = TRUE)
})

test_that("offset connectors between shapes keep label_sloped", {
  a <- ob_circle()
  b <- ob_circle(x = 6)
  off <- redefault(connect, from_offset = "north", to_offset = "north", label = "x")
  expect_false(off(a, b, label_sloped = FALSE)@label_sloped)
  expect_true(off(a, b)@label_sloped)
})

test_that("text that does not fit inside its shape gives one warning when drawn", {
  skip_on_cran()
  # the warnings from drawing a plot
  drawn <- function(p, size = 3) {
    f <- withr::local_tempfile(fileext = ".pdf")
    grDevices::pdf(f, size, size)
    on.exit(grDevices::dev.off())
    found <- character(0)
    withCallingHandlers(
      grid::grid.draw(p),
      ggdiagram_label_overflow = \(w) {
        found <<- c(found, cli::ansi_strip(conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    )
    gsub("\\s+", " ", found)
  }
  fill <- \(x, ...) ob_label(x, text_width = Inf, ...)
  long <- "Send the <b>form</b><br>to the {review} committee"
  tall <- ggdiagram() +
    ob_rectangle(width = 2, height = 0.3, label = fill(long)) +
    ob_circle(x = 3, label = fill("ok"))
  w <- drawn(tall)
  expect_length(w, 1)
  expect_match(w, "1 shape does not fit inside it: \"Send the form to the {review} committee\"", fixed = TRUE)
  expect_no_match(w, "ok")
  # it depends on the size of the figure
  expect_length(drawn(tall, 20), 0)
  # one warning for all of the labels, and none left over for the next plot
  two <- ob_rectangle(x = c(0, 3), width = 1, height = 0.3, label = fill(c("one two three", "four five six")))
  expect_match(drawn(ggdiagram() + two), "2 shapes")
  expect_length(drawn(ggdiagram() + ob_circle(label = fill("ok"))), 0)
  # a word that is too wide
  wide <- ob_ellipse(a = 1, b = 3, label = fill("Internationalization"))
  expect_length(drawn(ggdiagram() + wide, 1.5), 1)
  # labels that do not fill their shape are left alone
  expect_length(drawn(ggdiagram() + ob_rectangle(width = 2, height = 0.3, label = ob_label(long, text_width = 1))), 0)
  # nodes of a graph
  g <- ob_graph(
    data.frame(from = "a", to = "Uses far more words than the node has room for"),
    node = redefault(ob_rectangle, width = 2, height = 0.5)
  )
  expect_match(drawn(ggdiagram() + g), "Uses far more words")
})

test_that("words_stick_out() compares words with an outline", {
  square <- cbind(c(0, 4, 4, 0), c(0, 0, 4, 4))
  word <- \(l, r, b, t) data.frame(left = l, right = r, bottom = b, top = t)
  expect_false(words_stick_out(word(1, 3, 1, 2), square))
  expect_true(words_stick_out(word(1, 5, 1, 2), square))
  expect_true(words_stick_out(rbind(word(1, 3, 1, 2), word(1, 3, 3, 5)), square))
  # a notch in the outline that reaches into a word
  notched <- cbind(c(0, 4, 4, 2, 0), c(0, 0, 4, 1.5, 4))
  expect_true(words_stick_out(word(0.5, 3.5, 1, 2), notched))
})

# Labels whose boxes share a size ----

# the widths and heights (mm) of the labels' boxes in a drawn plot
drawn_label_boxes <- function(x, ...) {
  grDevices::pdf(NULL, 5, 4)
  on.exit(grDevices::dev.off())
  g <- ggplot2::ggplotGrob(ggdiagram(...) + x)
  boxes <- list()
  find <- function(x) {
    if (inherits(x, c("richtext_grob", "textbox_grob"))) {
      boxes[[length(boxes) + 1]] <<- c(
        width = grid::convertWidth(grid::grobWidth(x), "mm", valueOnly = TRUE),
        height = grid::convertHeight(grid::grobHeight(x), "mm", valueOnly = TRUE)
      )
    } else {
      for (k in x$children) find(k)
    }
  }
  find(g$grobs[[which(g$layout$name == "panel")]])
  do.call(rbind, boxes)
}

test_that("labels share the size of the largest of them", {
  skip_on_cran()
  text <- c("a", "the longest of them", "two<br>lines")
  at <- ob_point(0, 1:3)
  each <- do.call(rbind, lapply(text, \(i) drawn_label_boxes(ob_label(i))))
  widest <- max(each[, "width"])
  tallest <- max(each[, "height"])
  both <- ob_label(text, at, same_width = TRUE, same_height = TRUE)
  b <- drawn_label_boxes(both)
  expect_equal(b[, "width"], rep(widest, 3), tolerance = 1e-4)
  expect_equal(b[, "height"], rep(tallest, 3), tolerance = 1e-4)
  # one of the two
  b <- drawn_label_boxes(ob_label(text, at, same_width = TRUE))
  expect_equal(b[, "width"], rep(widest, 3), tolerance = 1e-4)
  expect_equal(sort(b[, "height"]), sort(each[, "height"]), tolerance = 1e-4)

  # a label taken from the others keeps its size, however often
  expect_equal(drawn_label_boxes(both[2:3][2])[1, ], c(width = widest, height = tallest), tolerance = 1e-4)
  expect_equal(drawn_label_boxes(bind(unbind(both)))[, "width"], rep(widest, 3), tolerance = 1e-4)

  # later changes count
  same <- \(x, ...) diff(range(drawn_label_boxes(x, ...)[, "width"]))
  changed <- both
  changed@label[1] <- "a text that is longer than the longest of them"
  expect_gt(drawn_label_boxes(changed)[1, "width"], widest + 5)
  expect_equal(same(changed), 0, tolerance = 1e-4)
  changed <- both
  changed[1] <- ob_label("another text that is longer than the longest")
  expect_equal(same(changed), 0, tolerance = 1e-4)
  changed@size <- 20
  expect_equal(same(changed), 0, tolerance = 1e-4)
  withr::defer(ggdiagram())
  expect_equal(same(both, font_size = 20), 0, tolerance = 1e-4)
  ggdiagram()

  # only the labels that share, without those with a set width
  mixed <- bind(list(both, ob_label("x", ob_point(3, 1))))
  expect_equal(min(drawn_label_boxes(mixed)[, "width"]), each[1, "width"][[1]], tolerance = 0.3)
  expect_equal(mixed@same_width, c(TRUE, TRUE, TRUE, FALSE))
  wrapped <- ob_label(c("a", "bbbbb", "ccc ccc ccc"), at, same_width = TRUE, text_width = c(NA, NA, 1))
  expect_equal(diff(sort(drawn_label_boxes(wrapped)[, "width"])[1:2]), 0, tolerance = 1e-4)
})

test_that("connectors meet the box a label has among the others", {
  skip_on_cran()
  l <- ob_label(c("a", "the longest of them"), ob_point(c(0, 6), 0), same_width = TRUE)
  cut <- function(l) {
    grDevices::pdf(NULL, 5, 4)
    on.exit(grDevices::dev.off())
    g <- ggplot2::ggplotGrob(ggdiagram() + connect(l[1], l[2]))
    found <- NULL
    find <- function(x) {
      if (inherits(x, "arrow_path")) found <<- x else for (k in x$children) find(k)
    }
    find(g$grobs[[which(g$layout$name == "panel")]])
    # as in a panel, because the cut depends on the arrow as it is drawn
    grid::pushViewport(grid::viewport())
    grid::convertWidth(found$resect$fins, "mm", valueOnly = TRUE)
  }
  alone <- l
  alone@same_width <- FALSE
  expect_equal(
    cut(l) - cut(alone),
    (drawn_label_boxes(alone[2])[[1, "width"]] - drawn_label_boxes(alone[1])[[1, "width"]]) / 2,
    tolerance = 0.01
  )
})

test_that("same_width is checked, and text along a curve leaves it out", {
  expect_error(ob_label("a", same_width = "yes"), "same_width")
  expect_false(ob_label("a")@same_width)
  expect_false(ob_label("a", same_height = NA)@same_height)
  p <- ob_path(ob_point(0:2, c(0, 1, 0)), label = ob_label("a", same_width = TRUE))
  expect_no_warning(as.geom(p))
  a <- ob_array(ob_label("a", same_width = TRUE), k = 2, label = c("a", "bbb"))
  expect_equal(a@same_width, c(TRUE, TRUE))
})

# Binding objects given one by one ----

test_that("bind() takes objects one by one as well as in a list", {
  skip_on_cran()
  a <- ob_circle(label = "a")
  b <- ob_circle(x = 3, label = "b")
  r <- ob_rectangle(x = 6)
  expect_equal(bind(a, b)@center@x, c(0, 3))
  expect_equal(bind(a, b)@label@label, c("a", "b"))
  expect_equal(bind(a, list(b, b))@length, 3)
  expect_equal(bind(list(a), b)@length, 2)
  expect_equal(bind(a)@length, 1)
  mixed <- bind(a, r)
  expect_true(S7::S7_inherits(mixed, ob_shape_list))
  expect_equal(length(mixed), 2)
  expect_equal(bind(mixed, b)[[1]]@length, 2)
  expect_equal(bind(a, bind(b, r))[[1]]@length, 2)
  # labels, angles, and styles
  expect_equal(bind(ob_label("a"), ob_label("b"))@label, c("a", "b"))
  expect_equal(bind(degree(10), degree(20))@degree, c(10, 20))
  expect_equal(bind(ob_style(color = "red"), ob_style(color = "blue"))@color, c("red", "blue"))
  # named arguments are properties
  expect_equal(unique(bind(a, b, color = "red")@color), "red")
  expect_equal(bind(a, color = "red")@color, "red")
  expect_error(bind(a, "b"), "takes ggdiagram objects, not a string")
  expect_error(bind(list(a), 3), "takes ggdiagram objects, not a number")
})

# Outlines of shapes whose color is not set ----

test_that("shapes given only a fill have a black outline", {
  skip_on_cran()
  shapes <- list(
    ob_block_arrow, ob_callout, ob_circle, ob_cloud, ob_cylinder,
    ob_ellipse, ob_rectangle, ob_trapezoid
  )
  for (f in shapes) {
    d <- ggplot2::ggplot_build(ggdiagram() + f(fill = "gray80"))@data[[1]]
    expect_equal(unique(d$colour), "black")
    d <- ggplot2::ggplot_build(ggdiagram() + f(fill = "gray80", color = NA))@data[[1]]
    expect_true(all(is.na(d$colour)))
  }
})

# names<- ----
test_that("names<- sets the ids and prints nothing", {
  # a stray print("hello") ran on every assignment until 2026-12
  c3 <- ob_circle(x = 1:3)
  expect_silent(names(c3) <- c("a", "b", "c"))
  expect_equal(c3@id, c("a", "b", "c"))
  expect_equal(names(c3), c("a", "b", "c"))
  expect_error(
    names(c3) <- c("a", "b"),
    "Can't assign a vector of names with length 2 to a shape with length 3"
  )
})

# Polygons, paths, Bezier curves, and labels are shapes ----
# They inherited has_style only until 2026-12, so length() was 1 for any
# number of shapes, names<- failed for more than one, and unique() failed.
tri <- ob_point(c(0, 1, 0), c(0, 0, 1))
two_shapes <- list(
  polygon = ob_polygon(list(tri, tri + ob_point(3, 0))),
  path = ob_path(list(tri, tri + ob_point(3, 0))),
  bezier = ob_bezier(list(tri, tri + ob_point(3, 0))),
  label = ob_label(c("a", "b"))
)

test_that("polygons, paths, Bezier curves, and labels are shapes", {
  for (nm in names(two_shapes)) {
    o <- two_shapes[[nm]]
    expect_true(S7::S7_inherits(o, shape), info = nm)
    # length() counts shapes, not the object
    expect_equal(length(o), 2L, info = nm)
    expect_equal(length(o), o@length, info = nm)
    names(o) <- c("first", "second")
    expect_equal(o@id, c("first", "second"), info = nm)
    expect_equal(o["second"]@id, "second", info = nm)
  }
})

test_that("unique() drops repeated shapes and keeps different ones", {
  # polygons, paths, and curves: a repeat is dropped, styles tell shapes apart
  same <- list(tri, tri)
  expect_equal(unique(ob_polygon(same))@length, 1)
  expect_equal(unique(ob_path(same))@length, 1)
  expect_equal(unique(ob_bezier(same))@length, 1)
  p <- unique(ob_polygon(list(tri, tri, tri), color = c("red", "red", "blue")))
  expect_equal(p@length, 2)
  expect_equal(p@color, c("red", "blue"))
  # the first of the repeats is kept, with its place in the order
  p2 <- ob_polygon(list(tri, tri + ob_point(3, 0), tri))
  expect_equal(unique(p2)@p[[2]]@x, tri@x + 3)
  # polygons keep their labels
  pl <- unique(ob_polygon(list(tri, tri, tri + ob_point(3, 0)), label = c("A", "A", "B")))
  expect_equal(pl@label@label, c("A", "B"))
  # labels keep their text (shapes' unique() once replaced it with the center)
  expect_equal(unique(ob_label(c("a", "b", "a")))@label, c("a", "b"))
  # the same text in two places is two labels
  l <- unique(ob_label(c("a", "a"), center = ob_point(c(0, 1), c(0, 0))))
  expect_equal(l@length, 2)
  expect_equal(l@center@x, c(0, 1))
  # one shape is returned as it is
  expect_equal(unique(ob_label("a"))@label, "a")
})

test_that("closed shapes are chosen by position, id, or place in a grid", {
  skip_on_cran()
  shapes <- list(
    ob_circle, ob_ellipse, ob_rectangle, ob_ngon, ob_intercept, ob_reuleaux,
    ob_star, ob_trapezoid, ob_block_arrow, ob_cylinder, ob_cloud, ob_callout
  )
  for (shape in shapes) {
    x <- shape(
      ob_point(c(0, 3, 6), 0),
      fill = c("red", "green", "blue"),
      label = c("A", "B", "C"),
      id = c("a", "b", "c")
    )
    same <- list(x[c(3, 1)], x[c("c", "a")], x[c(TRUE, FALSE, TRUE)][2:1])
    for (y in same) {
      expect_identical(S7::S7_class(y), S7::S7_class(x))
      expect_equal(y@center@x, c(6, 0))
      expect_equal(y@fill, c("blue", "red"))
      expect_equal(y@id, c("c", "a"))
      expect_equal(y@label@label, c("C", "A"))
      expect_equal(y@label@center@x, c(6, 0))
    }
    expect_error(x["d"], "no objects")
    g <- ob_array(shape(), k = c(2, 3))
    expect_equal(g[2, 3]@id, "r2c3")
    expect_equal(g[1, ]@id, c("r1c1", "r1c2", "r1c3"))
  }
  polygons <- ob_polygon(
    list(ob_point(c(0, 1, 1), c(0, 0, 1)), ob_point(c(3, 4, 4), c(0, 0, 1))),
    label = c("A", "B"),
    id = c("a", "b")
  )
  expect_equal(polygons["b"]@label@label, "B")
  expect_equal(polygons["b"]@p[[1]]@x, c(3, 4, 4))
})

test_that("a rectangle with no border has none when sliced, as other shapes do (ARG-2b)", {
  for (shape in list(ob_circle, ob_ellipse, ob_rectangle, ob_ngon)) {
    x <- bind(c(shape(color = NA), shape(color = "red")))
    expect_identical(x[1]@color, NA_character_)
    expect_identical(x[2]@color, "red")
  }
})

test_that("shapes of a class derived from ggdiagram's keep their size when chosen", {
  # "ggdiagram" is the package of a class made in its namespace, where
  # R CMD check runs the tests
  for (package in list(NULL, "ggdiagram")) {
    kid <- S7::new_class("kid", ob_circle, package = package)
    x <- kid(center = ob_point(c(0, 5), 0), radius = c(2, 3))
    expect_equal(x[2]@radius, 3)
    expect_equal(x[2]@center@x, 5)
    expect_equal(unique(x)@radius, c(2, 3))
  }
  expect_identical(S7::S7_class(ob_circle()[1]), ob_circle)
})

# Objects with no shapes ----

two_of_each <- function() {
  p <- ob_point(c(0, 3), 0)
  mm <- grid::unit(2, "mm")
  corners <- list(
    ob_point(c(0, 1, 1), c(0, 0, 1)),
    ob_point(c(3, 4, 4), c(0, 0, 1))
  )
  ab <- c("a", "b")
  list(
    point = p,
    circle = ob_circle(p, label = ab),
    ellipse = ob_ellipse(p, label = ab),
    rectangle = ob_rectangle(p, label = ab),
    rectangle_mm = ob_rectangle(p, vertex_radius = mm),
    rectangle_corner = ob_rectangle(p, vertex_radius = c(northwest = 0.2)),
    ngon = ob_ngon(p, label = ab),
    ngon_mm = ob_ngon(p, vertex_radius = mm),
    intercept = ob_intercept(p),
    reuleaux = ob_reuleaux(p),
    star = ob_star(p),
    trapezoid = ob_trapezoid(p),
    block_arrow = ob_block_arrow(p),
    cylinder = ob_cylinder(p),
    cloud = ob_cloud(p),
    callout = ob_callout(p),
    arc = ob_arc(p, end = 90, label = ab),
    segment = ob_segment(p, ob_point(5, 5), label = ab),
    line = ob_line(slope = 1:2, intercept = 0),
    brace = ob_brace(p, ob_point(5, 5), label = ab),
    `function` = ob_function(c(sin, cos), xlim = c(0, 1)),
    polygon = ob_polygon(corners, label = ab),
    path = ob_path(corners, label = ab),
    bezier = ob_bezier(corners, label = ab),
    label = ob_label(ab, center = p)
  )
}

test_that("choosing none of an object's shapes gives an object with none", {
  skip_on_cran()
  shapes <- two_of_each()
  for (nm in names(shapes)) {
    x <- shapes[[nm]]
    expect_equal(x@length, 2, label = nm)
    for (none in list(x[integer(0)], x[c(FALSE, FALSE)], x[-(1:2)], x[0])) {
      expect_identical(S7::S7_class(none), S7::S7_class(x), label = nm)
      expect_equal(none@length, 0, label = nm)
      expect_length(none, 0)
      expect_equal(nrow(none@tibble), 0, label = nm)
    }
  }
  x <- ob_rectangle(ob_point(c(0, 3), 0), width = 1:2)
  expect_equal(x[x@width > 99]@length, 0)
  expect_equal(x[x@width > 1]@width, 2)
})

test_that("an object with no shapes stays that way, and adds nothing", {
  skip_on_cran()
  shapes <- two_of_each()
  one <- ob_star()
  for (nm in names(shapes)) {
    x <- shapes[[nm]]
    none <- x[integer(0)]
    expect_equal(none[integer(0)]@length, 0, label = nm)
    expect_equal(unique(none)@length, 0, label = nm)
    # the object itself, so that its class is not lost
    expect_identical(unbind(none), list(none), label = nm)
    expect_equal(bind(c(none, none))@length, 0, label = nm)
    expect_equal(bind(c(none, x))@length, 2, label = nm)
    expect_equal(bind(c(x, none, x[1]))@length, 3, label = nm)
    expect_length(as.geom(none), 0)
    expect_equal(rotate(none, 30)@length, 0, label = nm)
    expect_equal(stretch(none, 2)@length, 0, label = nm)
    if (nm != "line") {
      expect_equal(nudge(none, 1, 1)@length, 0, label = nm)
      expect_equal(rescale(none, 2)@length, 0, label = nm)
    }
    # a style has no shape to apply to
    none@color <- "red"
    expect_equal(none@length, 0, label = nm)
    expect_equal(nrow(none@tibble), 0, label = nm)
    p <- ggdiagram() + one + none
    expect_length(p$layers, 1)
  }
})

test_that("connect() and intersection() find nothing for an object with no shapes", {
  skip_on_cran()
  shapes <- two_of_each()
  target <- ob_circle(ob_point(9, 9))
  for (nm in names(shapes)) {
    none <- shapes[[nm]][integer(0)]
    for (s in list(connect(none, target), connect(target, none), connect(none, shapes[[nm]]))) {
      expect_true(S7::S7_inherits(s, ob_segment), label = nm)
      expect_equal(s@length, 0, label = nm)
    }
    for (p in list(intersection(none, target), intersection(target, none), intersection(none, none))) {
      expect_true(S7::S7_inherits(p, ob_point), label = nm)
      expect_equal(p@length, 0, label = nm)
    }
  }
})

test_that("connect() from nothing gives the class of connector asked for", {
  none <- ob_circle()[integer(0)]
  target <- ob_circle(ob_point(9, 9))
  expect_none <- function(s, class) {
    expect_true(S7::S7_inherits(s, class))
    expect_equal(s@length, 0)
    expect_length(as.geom(s), 0)
  }
  expect_none(connect(none, target, label = "a", color = "red"), ob_segment)
  expect_none(connect(none, target, arc_bend = 0), ob_segment)
  expect_none(connect(none, target, arc_bend = 0.5), ob_arc)
  expect_none(connect(none, target, from_offset = ob_polar(90, 1)), ob_bezier)
  expect_none(connect(none, target, route = "hv", vertex_radius = 0.1), ob_path)
  expect_none(connect_elbow(none, target), ob_path)
  # lists: empty, of empty objects, and with one of them
  expect_none(connect(list(), target), ob_segment)
  expect_none(connect(list(none, none), target), ob_segment)
  expect_equal(connect(list(none, ob_circle()), target)@length, 1)
  # connectors that hold none can be bound with others
  one <- connect(ob_circle(), target)
  expect_equal(bind(c(connect(none, target), one))@length, 1)
  # the arguments are still checked
  expect_error(connect(none, target, route = "zz"), "route")
})

test_that("place() of or beside an object with no shapes gives none", {
  skip_on_cran()
  shapes <- two_of_each()
  one <- ob_circle(ob_point(9, 9))
  for (nm in names(shapes)) {
    x <- shapes[[nm]]
    none <- x[integer(0)]
    placed <- list(
      place(none, one),
      place(none, ob_point(1, 1), "above"),
      place(none, one, where = c("left", "right")),
      place(x, one[integer(0)])
    )
    for (p in placed) {
      expect_identical(S7::S7_class(p), S7::S7_class(x), label = nm)
      expect_equal(p@length, 0, label = nm)
    }
    expect_equal(place(one, none)@length, 0, label = nm)
  }
  # a group always has members, so it cannot be placed beside nothing
  expect_error(place(ob_group(one, ob_circle()), one[integer(0)]), "holds no shapes")
})

test_that("place() keeps every point and line, with its id and style", {
  skip_on_cran()
  p <- ob_point(1:2, 0, color = c("red", "blue"), id = c("a", "b"))
  l <- ob_line(slope = 1:2, intercept = 0, color = c("red", "blue"), id = c("a", "b"))
  c1 <- ob_circle(radius = 1, color = "green")
  e1 <- ob_ellipse(a = 2, b = 1)
  square <- ob_polygon(ob_point(c(-1, 1, 1, -1), c(-1, -1, 1, 1)))
  expect_kept <- function(placed) {
    expect_equal(placed@length, 2)
    expect_equal(nrow(placed@tibble), 2)
    expect_equal(placed@color, c("red", "blue"))
    expect_equal(placed@id, c("a", "b"))
  }

  # two beside one go to the same place
  beside <- list(c1, ob_point(0, 0), e1, square)
  at <- c(2, 1, 3, 2)
  for (i in seq_along(beside)) {
    q <- place(p, beside[[i]])
    expect_kept(q)
    expect_equal(q@x, rep(at[i], 2))
    expect_equal(q@y, c(0, 0))
  }
  expect_equal(place(ob_point(1:2, 0), c1)@length, 2)
  for (o in list(c1, e1)) {
    m <- place(l, o)
    expect_kept(m)
    expect_equal(m@xintercept, rep(if (identical(o, c1)) 2 else 3, 2))
  }

  # two to two places, and one to two
  expect_kept(place(p, c1, where = c("left", "right")))
  expect_equal(place(p, c1, where = c("left", "right"))@x, c(-2, 2))
  expect_kept(place(l, c1, where = c("left", "right")))
  expect_equal(place(p[1], c1, where = c("left", "right"))@x, c(-2, 2))
  one <- place(l[1], c1, where = c("left", "right"))
  expect_equal(one@xintercept, c(-2, 2))
  # the style is the line's, not the circle's
  expect_equal(one@color, "red")
})

# Positions past the end ----

test_that("a position past the last of an object's shapes is an error", {
  skip_on_cran()
  shapes <- two_of_each()
  for (nm in names(shapes)) {
    x <- shapes[[nm]]
    expect_error(x[9], "no object at position 9", label = nm)
    expect_error(x[c(1, 3, 4)], "no objects at positions 3 and 4", label = nm)
    expect_error(x[c(TRUE, FALSE, TRUE)], "no object at position 3", label = nm)
    expect_error(x[0][1], "no object at position 1", label = nm)
    # as with vectors, leaving out what is not there leaves out nothing
    expect_equal(x[-9]@length, 2, label = nm)
    expect_equal(x[2]@length, 1, label = nm)
  }
  # the error is of what the user called
  err <- rlang::catch_cnd(shapes$circle[9], "error")
  expect_equal(deparse(conditionCall(err)), "shapes$circle[9]")
})

test_that("a shape past the last label is chosen without one", {
  x <- ob_circle(ob_point(c(0, 3), 0))
  x@label <- ob_label("A", center = ob_point(0, 0))
  expect_equal(x[1]@label@label, "A")
  expect_identical(x[2]@label, character(0))
  expect_equal(x[2]@center@x, 3)
  expect_error(x@label[2], "no object at position 2")
})

# unique() ----

test_that("unique() leaves out only shapes that repeat an earlier one", {
  skip_on_cran()
  shapes <- two_of_each()
  for (nm in names(shapes)) {
    x <- shapes[[nm]]
    u <- unique(x[c(1, 2, 1)])
    expect_identical(S7::S7_class(u), S7::S7_class(x), label = nm)
    expect_equal(u@tibble, x@tibble, label = nm)
    expect_equal(unique(x[c(1, 1)])@length, 1, label = nm)
    # shapes that differ only in a style are both kept
    y <- x[c(1, 1)]
    y@color <- c("red", "blue")
    expect_equal(unique(y)@color, c("red", "blue"), label = nm)
  }
})

test_that("unique() keeps shapes that differ only in their labels", {
  skip_on_cran()
  shapes <- two_of_each()
  # these have no label that can be set
  shapes <- shapes[setdiff(names(shapes), c("point", "line", "label"))]
  at <- ob_point(c(1, 1), 0)
  for (nm in names(shapes)) {
    x <- shapes[[nm]][c(1, 1)]
    x@label <- ob_label(c("p", "q"), center = at)
    expect_equal(unique(x)@label@label, c("p", "q"), label = nm)
    x@label <- ob_label("p", center = at, color = c("red", "blue"))
    expect_equal(unique(x)@label@color, c("red", "blue"), label = nm)
    x@label <- ob_label(c("p", "p"), center = at)
    expect_equal(unique(x)@length, 1, label = nm)
    if (S7::prop_exists(x, "label_sloped")) {
      x@label_sloped <- c(TRUE, FALSE)
      expect_equal(unique(x)@length, 2, label = nm)
    }
  }
})

# Geom defaults ----

# the font sizes and line widths in a drawing of a plot
drawn_styles <- function(p) {
  f <- withr::local_tempfile(fileext = ".svg")
  svglite::svglite(f, 5, 5)
  print(p)
  grDevices::dev.off()
  s <- paste(readLines(f), collapse = " ")
  found <- \(x) sort(unique(as.numeric(sub(".*: ", "", regmatches(s, gregexpr(paste0(x, ": [0-9.]+"), s))[[1]]))))
  list(size = found("font-size"), linewidth = setdiff(found("stroke-width"), 0), svg = gsub("svglite[^ ;')]*|cp[A-Za-z0-9+/=]+", "", s))
}

test_that("the defaults of ggdiagram() are for its own plot", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  now <- \() lapply(unlist(geoms_with_defaults()), \(g) g$default_aes)
  before <- now()
  plain <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::geom_line()
  plain_drawn <- drawn_styles(plain)
  small <- ggdiagram(font_size = 8, linewidth = 1) + ob_circle(label = "A")
  small_drawn <- drawn_styles(small)
  expect_equal(small_drawn$size, 8)

  large <- ggdiagram(font_size = 20, linewidth = 4, point_size = 9) +
    ob_circle(label = "B") +
    ob_point(2, 2)
  expect_equal(drawn_styles(large)$size, 20)
  expect_gt(max(drawn_styles(large)$linewidth), max(small_drawn$linewidth))
  # neither the other diagram nor an ordinary plot changes
  expect_identical(drawn_styles(small), small_drawn)
  expect_identical(drawn_styles(plain), plain_drawn)
  expect_identical(now(), before)
  # layers added after another diagram is started
  expect_equal(drawn_styles(small + ob_label("C", ob_point(3, 3)))$size, 8)
  # layers from ggplot2, and objects made into layers beforehand
  l <- as.geom(ob_rectangle(label = "D"))
  expect_equal(drawn_styles(ggdiagram(font_size = 20) + l)$size, 20)
  built <- ggplot2::ggplot_build(large + ggplot2::geom_point(ggplot2::aes(x, y), data.frame(x = 1, y = 1)))
  expect_equal(utils::tail(built@data, 1)[[1]]$size, 9)
})

test_that("the defaults are put back after an error", {
  size <- ggplot2::GeomPoint$default_aes$size
  p <- ggdiagram(point_size = 9)
  expect_error(with_geom_defaults(p, stop("no")), "no")
  expect_identical(ggplot2::GeomPoint$default_aes$size, size)
  expect_equal(with_geom_defaults(p, ggplot2::GeomPoint$default_aes$size), 9)
  # within another plot's, and a plot without defaults of its own
  expect_equal(
    with_geom_defaults(p, {
      with_geom_defaults(ggdiagram(point_size = 3), NULL)
      with_geom_defaults(ggplot2::ggplot(), ggplot2::GeomPoint$default_aes$size)
    }),
    9
  )
})

test_that("a plot started with ggplot() uses the defaults of the session", {
  skip_if_not_installed("svglite")
  old <- ggtext::GeomRichText$default_aes
  withr::defer({
    g <- ggtext::GeomRichText
    g$default_aes <- old
  })
  ggplot2::update_geom_defaults(ggtext::GeomRichText, list(size = 17 / ggplot2::.pt))
  ggdiagram(font_size = 9)
  p <- ggplot2::ggplot() + ob_label("A") + ggplot2::theme_void()
  expect_equal(drawn_styles(p)$size, 17)
})

test_that("labels that share a size, and connectors to them, use the plot's font", {
  skip_on_cran()
  skip_if_not_installed("svglite")
  steps <- ob_label(c("a", "a much longer one"), ob_point(0, c(0, 3)), same_width = TRUE)
  plot <- \(size) ggdiagram(font_size = size) + steps + connect(steps[1], steps[2])
  # as when the font is given to the labels
  own <- steps
  own@size <- 20
  expect_identical(
    drawn_styles(plot(20))$svg,
    drawn_styles(ggdiagram(font_size = 20) + own + connect(own[1], own[2]))$svg
  )
  p <- plot(20)
  drawn <- drawn_styles(p)
  ggdiagram(font_size = 8)
  expect_identical(drawn_styles(p), drawn)

  # labels on lines are made last
  s <- ob_segment(ob_point(0, 0:1), ob_point(3, 1:2))
  s@label <- ob_label(c("a", "longer"), same_width = TRUE, sloped = FALSE)
  p <- ggdiagram(font_size = 20) + s
  drawn <- drawn_styles(p)
  ggdiagram(font_size = 8)
  expect_identical(drawn_styles(p), drawn)
})

test_that("diagrams combined with patchwork keep their own defaults", {
  skip_on_cran()
  skip_if_not_installed("patchwork")
  skip_if_not_installed("svglite")
  a <- ggdiagram(font_size = 8) + ob_circle(label = "A")
  b <- ggdiagram(font_size = 20) + ob_circle(label = "B")
  expect_equal(drawn_styles(patchwork::wrap_plots(a, b))$size, c(8, 20))
  expect_equal(drawn_styles(patchwork::wrap_plots(b, a))$size, c(8, 20))
})
