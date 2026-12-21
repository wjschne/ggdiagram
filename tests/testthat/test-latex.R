library(ggdiagram)
library(testthat)

# ── ob_latex ──────────────────────────────────────────────────────────────────
# ob_latex calls xelatex at construction time, so every test that needs a real
# object is guarded by `skip_if_not(latex_available, ...)`.
# A single shared base object (lx_base) is built here to avoid repeated LaTeX
# runs across property tests that don't require unique inputs.

latex_available <- nzchar(Sys.which("xelatex")) &&
  requireNamespace("pdftools", quietly = TRUE) &&
  requireNamespace("magick", quietly = TRUE) &&
  requireNamespace("janitor", quietly = TRUE)



# construction ----
test_that("ob_latex: basic construction produces correct S7 class", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  fn <- withr::local_tempfile()
  lx_base <- ob_latex("x^2", width = 1, filename = fn)
  expect_s3_class(lx_base, "ggdiagram::ob_latex")
  expect_equal(lx_base@hjust, 0.5) # default hjust / vjust are 0.5
  expect_equal(lx_base@vjust, 0.5)
  expect_equal(lx_base@angle@degree, 0) # angle is 0 degrees
  expect_equal(lx_base@density, 300) # density is 300
  expect_true(lx_base@math_mode) # math_mode is TRUE
  expect_identical(lx_base@fill, "white") # fill is 'white'
  expect_equal(lx_base@aspect_ratio, 1) # aspect_ratio is 1
  expect_true(lx_base@delete_files) #  delete_files TRUE
  expect_true(lx_base@force_recompile) # force_recompile TRUE
  expect_true(grepl("x^2", lx_base@tex, fixed = TRUE)) # @tex property contains the original equation
  expect_true(grepl("$x^2$", lx_base@tex, fixed = TRUE)) # @tex property wraps equation in math mode dollar signs
  expect_equal(lx_base@center@x, 0) # center defaults to (0, 0)
  expect_equal(lx_base@center@y, 0)
  expect_equal(lx_base@width, 1) # width is set to requested value
  expect_gt(lx_base@height, 0) # height is positive
  lx <- ob_latex("x",
                 center = ob_point(3, 4),
                 width = 1,
                 filename = fn)
  expect_equal(lx@center@x, 3) # custom center is stored correctly
  expect_equal(lx@center@y, 4)
  lx2 <- ob_latex(
    "x^2",
    width = 2,
    color = "red",
    fill = "grey80",
    filename = fn
  )
  expect_identical(lx2@color, "red") # color stored as given character string
  expect_identical(lx2@fill, "grey80") # fill stored as given character string
  lx2 <- ob_latex(
    "x^2",
    width = 2,
    filename = fn,
    latex_packages = "bm"
  )

  expect_false(grepl("$Hello$", lx2@tex, fixed = TRUE))
  expect_equal(lx2@height / lx_base@height, 2, tolerance = 0.01)
  # as.geom draws the image over the object's extent
  raster_extent <- function(x) {
    gp <- as.geom(x)[[1]][[1]]$geom_params
    c(gp$xmin, gp$xmax, gp$ymin, gp$ymax)
  }
  expect_equal(raster_extent(lx2), c(-1, 1, -lx2@height / 2, lx2@height / 2))
  # update adds the image and a blank layer that sets the limits
  u <- ggplot2::update_ggplot(lx2, ggdiagram())
  expect_length(u$layers, 2)
  expect_s3_class(u$layers[[1]]$geom, "GeomRasterAnn")
  expect_s3_class(u$layers[[2]]$geom, "GeomBlank")
  lx3 <- ob_latex(
    "x",
    height = 2,
    math_mode = FALSE,
    family = "Times New Roman",
    angle = 45,
    border = c(2, 3, 4, 5),
    fill = class_color("grey80"),
    latex_packages = "bm",
    filename = fn
  )
  # a rotated image covers the bounding box of its rectangle
  bb <- lx3@rectangle@bounding_box
  expect_equal(
    raster_extent(lx3),
    c(bb@center@x + c(-1, 1) * bb@width / 2, bb@center@y + c(-1, 1) * bb@height / 2)
  )
  expect_false(lx3@math_mode) # math_mode = FALSE omits dollar signs from tex
  expect_equal(lx3@height, 2) # height-based sizing respected when width is omitted
  expect_equal(lx3@angle@degree, 45) # angle
  expect_identical(lx3@fill, "#CCCCCCFF")
  expect_true(grepl("\\usepackage\\{bm\\}", lx3@tex)) #latex_packages injected into tex document
  expect_type(lx_base@image, "list") # @image is a list of length 1 for a scalar input
  expect_length(lx_base@image, 1)
  r <- lx_base@rectangle
  expect_s3_class(r, "ggdiagram::ob_rectangle") # @rectangle getter returns an ob_rectangle
  expect_equal(r@center@x, lx_base@center@x, tolerance = 1e-6) # @rectangle center matches @center
  expect_equal(r@center@y, lx_base@center@y, tolerance = 1e-6)

  expect_equal(r@width, lx_base@width) # @rectangle dimensions match @width and @height
  expect_equal(r@height, lx_base@height)
  lx <- lx_base
  lx@rectangle <- ob_rectangle(
    center = ob_point(5, 5),
    width = 3,
    height = 2,
    angle = degree(30)
  ) # @rectangle setter updates center, width, height, angle
  expect_equal(lx@center@x, 5)
  expect_equal(lx@center@y, 5)
  expect_equal(lx@width, 3)
  expect_equal(lx@height, 2)
  expect_equal(lx@angle@degree, 30)
  lx <- lx_base
  expect_error(lx@rectangle <- ob_point(1, 1),
               "`rectangle` must be an <ob_rectangle> object") # @rectangle setter errors on non-ob_rectangle input
  g <- as.geom(lx_base) # as.geom returns a list
  expect_type(g, "list")
  expect_length(g, 1)
  p_lx <- ggdiagram() + lx_base # ob_latex: + adds image layer to a ggplot
  expect_s3_class(p_lx, "ggplot")
  expect_length(p_lx$layers, 2)
  expect_s3_class(p_lx$layers[[1]]$geom, "GeomRasterAnn")
  expect_s3_class(p_lx$layers[[2]]$geom, "GeomBlank")
  placed <- place(lx_base, ob_point(0, 0), where = "right", sep = 0.5) # place(ob_latex, ob_point) returns ob_latex
  expect_s3_class(placed, "ggdiagram::ob_latex")

  placed <- place(lx_base, ob_point(0, 0), where = "right", sep = 0.5)
  expect_gt(placed@center@x, 0) # place to the right shifts center rightward

  placed <- place(lx_base, ob_circle(), where = "right", sep = 0.5)
  expect_s3_class(placed, "ggdiagram::ob_latex") # place(ob_latex, centerpoint) returns ob_latex

})

# fonts ----
test_that("ob_latex: Arial is the default font only where it is installed", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  ob_latex("x^2", width = 1, filename = "dflt", delete_files = FALSE)
  tex <- readLines("dflt.tex", warn = FALSE)
  expect_true(any(grepl("\\IfFontExistsTF{Arial}{\\setmainfont{Arial}}{}", tex, fixed = TRUE)))
  # a family given is set as it is
  ob_latex("x^2", width = 1, filename = "fam", family = "Arial", delete_files = FALSE)
  expect_true(any(readLines("fam.tex", warn = FALSE) == "\\setmainfont{Arial}"))
})

test_that("ob_latex: a font that is not installed stops with LaTeX's reason", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  expect_error(
    suppressWarnings(utils::capture.output(
      ob_latex("x^2", width = 1, filename = "nofont", family = "No Such Font ggdiagram"),
      type = "message"
    )),
    "LaTeX did not make.*nofont.pdf.*cannot be found"
  )
})

# marked terms ----
test_that("ob_latex: R colors in \\eqmark are defined for LaTeX", {
  out <- ggdiagram:::latex_mark_colors(
    c("\\eqmark[red]{a}{x} + \\eqmark[teal]{b}{y}", "\\eqmark{c}{z}")
  )
  # red is an R color, teal (an xcolor name) is not
  expect_equal(out$tex[1], "\\eqmark[ggdmark1]{a}{x} + \\eqmark[teal]{b}{y}")
  expect_equal(out$tex[2], "\\eqmark{c}{z}")
  expect_equal(out$colors, rep("\\definecolor{ggdmark1}{HTML}{FF0000}", 2))
  expect_equal(
    ggdiagram:::latex_mark_colors("x^2"),
    list(tex = "x^2", colors = "")
  )
})

test_that("ob_latex: the plot's limits include the whole image", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  eq <- ob_latex("x + y", width = 4, center = ob_point(1, 2), filename = "limits")
  # nothing else in the plot, so only the image sets the limits
  b <- ggplot2::ggplot_build(ggplot2::ggplot() + eq)
  pp <- b$layout$panel_params[[1]]
  expect_lte(pp$x.range[1], 1 - 2)
  expect_gte(pp$x.range[2], 1 + 2)
  expect_lte(pp$y.range[1], 2 - eq@height / 2)
  expect_gte(pp$y.range[2], 2 + eq@height / 2)
  # turned, the bounding box of the turned image is inside
  tilted <- ob_latex("x + y", width = 4, angle = 30, filename = "tilted")
  bt <- ggplot2::ggplot_build(ggplot2::ggplot() + tilted)
  box <- tilted@rectangle@bounding_box
  ppt <- bt$layout$panel_params[[1]]
  expect_lte(ppt$x.range[1], box@west@x)
  expect_gte(ppt$x.range[2], box@east@x)
})

test_that("ob_latex: an equation without marks has none", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  eq <- ob_latex("x^2", width = 1, filename = "plain", delete_files = FALSE)
  expect_equal(nrow(eq@mark_boxes), 0)
  expect_null(eq@marks)
  # the commands for marks are added only where they are used
  expect_false(any(grepl("zref", readLines("plain.tex", warn = FALSE))))
})

test_that("ob_latex: @marks are rectangles around the marked terms", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  eq <- ob_latex(
    "\\eqmark[red]{obs}{X_i} = \\eqmark{true}{T_i} + \\eqmark{err}{E_i}",
    width = 6,
    filename = "marked"
  )
  mk <- eq@marks
  expect_s7_class(mk, ob_rectangle)
  expect_equal(mk@id, c("obs", "true", "err"))
  expect_equal(eq@mark_boxes$equation, rep(1L, 3))
  # in reading order, inside the equation, and not overlapping
  r <- eq@rectangle
  expect_true(all(mk@west@x > r@west@x & mk@east@x < r@east@x))
  expect_true(all(mk@south@y > r@south@y & mk@north@y < r@north@y))
  expect_true(all(mk@east@x[1:2] < mk@west@x[2:3]))
  # the terms have the same height and baseline
  expect_equal(mk@height, rep(mk@height[1], 3))
  expect_equal(mk@south@y, rep(mk@south@y[1], 3))
  # X_i is the widest term: X is wider than T
  expect_gt(mk@width[1], mk@width[2])
  # moved with the equation
  moved <- place(eq, ob_point(10, 5), where = "right", sep = 1)
  shift <- moved@rectangle@center - eq@rectangle@center
  expect_equal(moved@marks@center@x - mk@center@x, rep(shift@x, 3))
  expect_equal(moved@marks@center@y - mk@center@y, rep(shift@y, 3))
  # and with its justification: hjust = 0 puts its left edge at the center
  eq@hjust <- 0
  expect_equal(eq@marks@center@x - mk@center@x, rep(eq@width / 2, 3))
})

test_that("ob_latex: @marks turn with the equation", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  eq <- ob_latex("a + \\eqmark{b}{b}", width = 2, filename = "turn")
  flat <- eq@marks
  eq@angle <- degree(90)
  up <- eq@marks
  expect_equal(up@angle@degree, 90)
  expect_equal(c(up@width, up@height), c(flat@width, flat@height))
  # a quarter turn about the equation's center
  d <- flat@center - eq@center
  expect_equal(c(up@center@x, up@center@y), c(eq@center@x - d@y, eq@center@y + d@x))
})

test_that("ob_latex: marks keep the math style and work in text", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  # the same term, marked in display style and in text style
  eq <- ob_latex(
    "\\displaystyle \\eqmark{d}{\\frac{a}{b}} \\textstyle \\eqmark{t}{\\frac{a}{b}}",
    width = 3,
    filename = "styles"
  )
  mk <- eq@marks
  expect_gt(mk["d"]@height, 1.3 * mk["t"]@height)
  # outside math
  tx <- ob_latex(
    "Some \\eqmark[blue]{w}{words}",
    math_mode = FALSE,
    width = 3,
    filename = "text"
  )
  expect_equal(tx@marks@id, "w")
  expect_gt(tx@marks@west@x, tx@rectangle@center@x)
})

test_that("ob_latex: each equation of an object has its own marks", {
  skip_on_cran()
  skip_if_not(latex_available, "xelatex not available")
  withr::local_dir(withr::local_tempdir())
  eq <- ob_latex(
    c("\\eqmark{a}{a} + b", "c + \\eqmark{d}{d}"),
    center = ob_point(c(0, 5), c(0, 0)),
    width = 2,
    filename = c("first", "second")
  )
  expect_equal(eq@mark_boxes$equation, 1:2)
  expect_equal(eq@marks@id, c("a", "d"))
  expect_lt(eq@marks["a"]@center@x, 0)
  expect_gt(eq@marks["d"]@center@x, 5)
})
