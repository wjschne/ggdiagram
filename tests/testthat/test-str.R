library(ggdiagram)
library(testthat)

# ── str methods ───────────────────────────────────────────────────────────────
# Helper: collapse capture.output() into one searchable string
str_out <- function(x) suppressMessages(paste(capture.output(str(x)), collapse = "\n"))

# ── ob_point ──────────────────────────────────────────────────────────────────
test_that("str ob_point: header names the class", {
  expect_match(str_out(ob_point()), "<ggdiagram::ob_point>", fixed = TRUE)
})


test_that("str ob_point: output shows @x and @y properties", {
  out <- str_out(ob_point())
  expect_true(grepl("@ x", out))
  expect_true(grepl("@ y", out))
})

test_that("str ob_point: output reflects actual coordinate values", {
  out <- str_out(ob_point(3, 4))
  expect_match(out, "@ x: num 3", fixed = TRUE)
  expect_match(out, "@ y: num 4", fixed = TRUE)
})

test_that("str ob_point: omitted properties listed under 'Other props'", {
  expect_true(grepl("Other props", str_out(ob_point())))
})

# ── ob_polar ──────────────────────────────────────────────────────────────────
test_that("str ob_polar: shows x and y too", {
  out <- str_out(ob_polar(r = 2, theta = degree(90)))
  expect_match(out, "<ggdiagram::ob_polar>", fixed = TRUE)
  expect_match(out, "@ y    : num 2", fixed = TRUE)
})


test_that("str ob_polar: output shows r and theta", {
  out <- str_out(ob_polar(r = 2, theta = degree(90)))
  expect_true(grepl("@ r", out))
  expect_true(grepl("@ theta", out))
})

# ── degree / radian / turn ────────────────────────────────────────────────────
test_that("str degree: shows degrees", {
  # (before, it showed the angle in turns, e.g. 0.125, as stored)
  expect_identical(str_out(degree(45)), '[1] "45\u00b0"')
  expect_identical(str_out(degree(c(0, 90))), '[1] "0\u00b0"  "90\u00b0"')
  # also inside shapes
  out <- str_out(ob_arc(start = 0, end = 90, radius = 1))
  expect_match(out, '@ end   : [1] "90\u00b0"', fixed = TRUE)
})

test_that("str radian: shows multiples of pi", {
  expect_identical(str_out(radian(pi / 2)), '[1] "0.5\u03c0"')
})

test_that("str radian: output contains pi symbol", {
  expect_true(grepl("\u03c0", str_out(radian(pi / 4))))
})

test_that("str turn: shows turns", {
  expect_identical(str_out(turn(0.5)), '[1] ".50"')
})

test_that("str turn: output contains the turn fraction", {
  expect_true(grepl(".25", str_out(turn(0.25))))
})

# ── class_color ───────────────────────────────────────────────────────────────
test_that("str class_color: header names the class", {
  out <- str_out(class_color("blue"))
  expect_match(out, "<ggdiagram::class_color>", fixed = TRUE)
  expect_match(out, '@ color: chr "#0000FFFF"', fixed = TRUE)
})

test_that("str class_color: output shows @color property", {
  expect_true(grepl("@ color", str_out(class_color("red"))))
})

test_that("str class_color: output reflects the hex value of the color", {
  expect_true(grepl("#FF0000", str_out(class_color("red"))))
})

test_that("str class_color: computed properties listed under 'Other props'", {
  expect_true(grepl("Other props", str_out(class_color("red"))))
})



# ── ob_style ──────────────────────────────────────────────────────────────────
test_that("str ob_style: an empty style shows only the header", {
  out <- str_out(ob_style())
  expect_match(out, "<ggdiagram::ob_style>", fixed = TRUE)
  expect_false(grepl("@", out, fixed = TRUE))
  out2 <- str_out(ob_style(color = "red", fill = "blue"))
  expect_match(out2, '@ color: chr "red"', fixed = TRUE)
  expect_match(out2, '@ fill : chr "blue"', fixed = TRUE)
})


test_that("str ob_style: output shows only non-empty properties", {
  out <- str_out(ob_style(color = "red"))
  expect_true(grepl("@ color", out))
  expect_false(grepl("@ fill", out))   # fill was not set
})

test_that("str ob_style: multiple set properties all appear", {
  out <- str_out(ob_style(color = "red", fill = "blue", alpha = 0.5))
  expect_true(grepl("@ color", out))
  expect_true(grepl("@ fill",  out))
  expect_true(grepl("@ alpha", out))
})


# ── ob_label ──────────────────────────────────────────────────────────────────
test_that("str ob_label: header names the class", {
  expect_match(str_out(ob_label("Hello")), "<ggdiagram::ob_label>", fixed = TRUE)
})


test_that("str ob_label: output shows @label and @center properties", {
  out <- str_out(ob_label("Hello"))
  expect_true(grepl("@ label",  out))
  expect_true(grepl("@ center", out))
})

test_that("str ob_label: output reflects label text", {
  expect_match(str_out(ob_label("Hello")), '@ label : chr "Hello"', fixed = TRUE)
})

# ── class_arrowhead ───────────────────────────────────────────────────────────
test_that("str class_arrowhead: describes and shows the matrix", {
  ah <- ggdiagram:::class_arrowhead(matrix(c(0, 1, 0, 0, 0, 1), ncol = 2))
  out <- str_out(ah)
  expect_match(out, "<class_arrowhead>", fixed = TRUE)
  expect_match(out, "A matrix with 2 columns and 3 rows.", fixed = TRUE)
})




# ── class_margin ──────────────────────────────────────────────────────────────
test_that("str class_margin: header names the class", {
  expect_match(str_out(class_margin(c(1, 2, 3, 4))), "<class_margin>", fixed = TRUE)
})


test_that("str class_margin: output reflects the unit values", {
  out <- str_out(class_margin(c(1, 2, 3, 4)))
  expect_match(out, "1points 2points 3points 4points", fixed = TRUE)
})



# ── class_aesthetics_list ─────────────────────────────────────────────────────
test_that("str class_aesthetics_list: header names the class", {
  expect_match(
    str_out(ob_circle()@aesthetics),
    "<ggdiagram::class_aesthetics_list>",
    fixed = TRUE
  )
})


test_that("str class_aesthetics_list: output shows @required_aes property", {
  expect_match(
    str_out(ob_circle()@aesthetics),
    '@ required_aes     : chr [1:4] "x0" "y0" "r" "group"',
    fixed = TRUE
  )
})

test_that("str class_aesthetics_list: output shows @geom property", {
  expect_true(grepl("@ geom", str_out(ob_circle()@aesthetics)))
})

# ── ob_shape_list ─────────────────────────────────────────────────────────────
test_that("str ob_shape_list: shows each object", {
  out <- str_out(ob_shape_list(list(ob_point(), ob_circle())))
  expect_match(out, "<ob_shape_list>", fixed = TRUE)
  expect_match(out, "<ob_point>", fixed = TRUE)
  expect_match(out, "<ob_circle>", fixed = TRUE)
})



# ── already-covered classes: content tests ────────────────────────────────────
# test-misc.R already checks no-error for these; here we add content checks.

test_that("str ob_circle: output contains class header, center, and radius", {
  out <- str_out(ob_circle(radius = 3))
  expect_match(out, "<ggdiagram::ob_circle>", fixed = TRUE)
  expect_true(grepl("@ center", out))
  expect_match(out, "@ radius: num 3", fixed = TRUE)
})

test_that("str ob_rectangle: output contains class header and dimensions", {
  out <- str_out(ob_rectangle(width = 4, height = 2))
  expect_true(grepl("@ width",  out))
  expect_true(grepl("@ height", out))
})

test_that("str ob_ellipse: output contains class header and semi-axes", {
  out <- str_out(ob_ellipse(a = 3, b = 2))
  expect_true(grepl("@ a", out))
  expect_true(grepl("@ b", out))
})

test_that("str ob_segment: output contains class header and endpoints", {
  out <- str_out(ob_segment(ob_point(0, 0), ob_point(1, 1)))
  expect_true(grepl("@ p1", out))
  expect_true(grepl("@ p2", out))
})

test_that("str ob_arc: output contains class header", {
  out <- str_out(ob_arc(start = 0, end = 90, radius = 1))
  expect_match(out, "<ggdiagram::ob_arc>", fixed = TRUE)
})

test_that("str ob_bezier: output contains class header", {
  out <- str_out(ob_bezier(ob_point(c(0, 1, 2), c(0, 2, 0))))
  expect_match(out, "<ggdiagram::ob_bezier>", fixed = TRUE)
})

test_that("str ob_path: output contains class header", {
  out <- str_out(ob_path(ob_point(c(0, 1, 2), c(0, 2, 0))))
  expect_match(out, "<ggdiagram::ob_path>", fixed = TRUE)
})

test_that("str ob_polygon: output contains class header", {
  out <- str_out(ob_polygon(ob_point(c(0, 1, 2), c(0, 2, 0))))
  expect_match(out, "<ggdiagram::ob_polygon>", fixed = TRUE)
})

test_that("str ob_ngon: output contains class header", {
  out <- str_out(ob_ngon())
  expect_match(out, "<ggdiagram::ob_ngon>", fixed = TRUE)
})

test_that("str ob_reuleaux: output contains class header", {
  out <- str_out(ob_reuleaux())
  expect_match(out, "<ggdiagram::ob_reuleaux>", fixed = TRUE)
})


test_that("str() and print() write only to standard output", {
  # IDE variable panes capture str() output; messages would leak into the
  # console as stray headers
  objs <- list(
    class_color(c("red", "blue")),
    ob_circle(),
    ob_polygon(ob_point(c(0, 1, 0), c(0, 0, 1))),
    arrowhead(),
    ob_shape_list(list(ob_circle(), ob_point()))
  )
  for (o in objs) {
    expect_no_message(utils::capture.output(str(o)))
    expect_no_message(utils::capture.output(print(o)))
    # the header is captured along with everything else
    expect_true(any(grepl("<", utils::capture.output(str(o)), fixed = TRUE)))
  }
})
