html <- \(x) trimws(gsub("</?p>", "", markdown::mark(text = label_markdown(x))))

test_that("letters written as entities can be italic before a subscript", {
  skip_if_not_installed("markdown")
  expect_equal(html("*&beta;*~0*j*~"), "<em>\u03b2</em><sub>0<em>j</em></sub>")
  expect_equal(html("*&gamma;*~00~"), "<em>\u03b3</em><sub>00</sub>")
  expect_equal(html("*&#963;*^2^~*e*~"), "<em>\u03c3</em><sup>2</sup><sub><em>e</em></sub>")
  expect_equal(html("*&#x3B2;*~1~"), "<em>\u03b2</em><sub>1</sub>")
})

test_that("subscripts and superscripts can begin with punctuation", {
  skip_if_not_installed("markdown")
  expect_equal(html("x~*i*~"), "x<sub><em>i</em></sub>")
  expect_equal(html("x^-1^"), "x<sup>-1</sup>")
  expect_equal(html("x~*i*~^*2*^"), "x<sub><em>i</em></sub><sup><em>2</em></sup>")
  expect_equal(html("x^+^"), "x<sup>+</sup>")
})

test_that("other text is left as it is", {
  same <- c(
    NA, "", "a &lt; b", "x&nbsp;y", "&#60;b&#62;", "&notathing;", "&#0;",
    "about ~5 or ~6", "~~*gone*~~", "x~~*a*~~", "x\\~*a*~", "*X*~1*ij*~", "2^3", "a & b; c"
  )
  expect_identical(label_markdown(same), same)
  expect_identical(label_markdown(NA), NA)
  expect_identical(label_markdown(character(0)), character(0))
})

test_that("labels of all kinds are repaired when drawn, and kept as written", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  # labels are measured on the open device, and pdf() cannot draw Greek
  # letters on every platform
  ragg::agg_png(withr::local_tempfile(fileext = ".png"))
  withr::defer(grDevices::dev.off())
  text <- "*&beta;*~1~"
  drawn <- \(o) unique(unlist(lapply(
    ggplot2::ggplot_build(ggdiagram() + o)@data,
    \(d) as.character(d$label)
  )))
  p <- ob_point(0:1, 0)
  objects <- list(
    ob_label(text, p[1]),
    ob_circle(p[1], label = text),
    ob_segment(p[1], p[2], label = text),
    ob_arc(p[1], label = text),
    ob_label(text, p[1], text_width = 3)
  )
  for (o in objects) {
    expect_equal(drawn(o), "*\u03b2*~1~")
  }
  expect_equal(objects[[1]]@label, text)
})
