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

test_that("text that markdown reads as a list, heading, or link is as typed", {
  skip_if_not_installed("markdown")
  typed <- c(
    "+", "-", "*", "- 2", "+ a", "1.", "1. Consent", "1) x", "10. b", "#", "# trials", "## a",
    "> 5", ">5", "***", "---", "___", "* * *", "a\n==", "a\n--", "a\n- b", "a\n1. b", "- a\n- b",
    "- 1. a", "    code", "\tcode", "```", "~~~", "[1]: foo", "a | b\n--|--", "a\n\n- b",
    "www.temple.edu", "see https://www.temple.edu/a.b"
  )
  decode <- \(x) gsub("&gt;", ">", x, fixed = TRUE)
  expect_equal(html("a.b@temple.edu"), "a.b<span>@</span>temple.edu")
  expect_equal(label_markdown(label_markdown("a@b.org")), label_markdown("a@b.org"))
  for (x in typed) {
    out <- markdown::mark(text = label_markdown(x))
    expect_match(out, "^<p>[^<]*</p>\n(<p>[^<]*</p>\n)?$")
    out <- gsub("[[:space:]]+", " ", gsub("<[^>]*>", "", decode(out)))
    expect_equal(trimws(out), trimws(gsub("[[:space:]]+", " ", x)))
    # twice is the same as once
    expect_equal(label_markdown(label_markdown(x)), label_markdown(x))
  }
})

test_that("markdown that can be drawn is not escaped", {
  same <- c(
    "*a*", "**a**", "***a***", "**1. Consent**", "-2", "+1", "1.5", ".05", "#1", "a - b", "a > b",
    "a<br>- b", "a\nb", "x = 3", "p < .05", "[1]", "@a", "a @ b", "\\+", "1\\. a", "_a_",
    "<img src='https://www.a.org/b.png' width='30'/>", "![](https://www.a.org/b.png)",
    "<span style='color:red'>- a</span>"
  )
  expect_identical(label_markdown(same), same)
  expect_equal(label_markdown(c(NA, "+", "a")), c(NA, "\\+", "a"))
})

# the text drawn for a label, and where each piece of it starts (points)
drawn_text <- function(o, font_size = 14) {
  f <- withr::local_tempfile(fileext = ".svg")
  svglite::svglite(f, 4, 4)
  print(ggdiagram(font_size = font_size) + o)
  grDevices::dev.off()
  s <- paste(readLines(f), collapse = "")
  s <- regmatches(s, gregexpr("<text [^>]*>[^<]*<", s))[[1]]
  part <- \(p) ifelse(grepl(p, s), sub(p, "\\1", s), NA)
  data.frame(
    text = part(".*>([^<]*)<$"),
    x = as.numeric(part(".* x='([0-9.]+)'.*")),
    width = as.numeric(part(".*textLength='([0-9.]+)px'.*"))
  )
}

test_that("such labels are drawn, on shapes, lines, and curves, and wrapped", {
  skip_if_not_installed("svglite")
  p <- ob_point(c(0, 3), 0)
  # text on curves has soft hyphens and nonbreaking spaces
  as_typed <- \(x) gsub("\u00ad", "-", gsub("[ \u00a0]", "", paste(x, collapse = "")))
  for (x in c("+", "-", "1. Consent", "***", "www.temple.edu", "a@temple.edu")) {
    words <- as_typed(x)
    expect_equal(as_typed(drawn_text(ob_circle(label = x))$text), words)
    expect_equal(as_typed(drawn_text(ob_label(x, text_width = 3))$text), words)
    expect_equal(as_typed(drawn_text(ob_segment(p[1], p[2], label = x))$text), words)
    curve <- drawn_text(ob_arc(end = 180, label = ob_label(x, sloped = TRUE)))$text
    expect_equal(as_typed(curve), words)
  }
  expect_equal(ob_circle(label = "+")@label@label, "+")
  found <- check_diagram(ggdiagram() + ob_label(c("+", "***"), ob_point(c(0, 0), 0)))
  expect_match(found$message[1], "+", fixed = TRUE)
  expect_no_match(paste(found$message, collapse = ""), "\\", fixed = TRUE)
})

test_that("a nonbreaking space beside italics is drawn", {
  skip_if_not_installed("svglite")
  gap <- function(text, ...) {
    d <- drawn_text(ob_label(text, ...))
    i <- which(d$text == "=")
    d$x[i] - d$x[i - 1] - d$width[i - 1]
  }
  usual <- gap("*n* = 62")
  expect_gt(usual, 2)
  for (space in c("&nbsp;", "&#160;", "\u00a0")) {
    text <- paste0("*n*", space, "=", space, "62")
    expect_equal(gap(text), usual, tolerance = 0.01)
    expect_equal(gap(text, text_width = 4), usual, tolerance = 0.01)
  }
})
