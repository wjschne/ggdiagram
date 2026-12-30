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
    "about ~5 or ~6", "x ~~ y", "x~~y", "\\~~a~~", "\\`a\\`", "x\\~*a*~", "*X*~1*ij*~", "2^3", "a & b; c"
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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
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

test_that("code is monospaced and as typed", {
  skip_if_not_installed("markdown")
  mono <- \(x) paste0("<span style=\"font-family:mono\">", x, "</span>")
  expect_equal(html("`a*b_c*`"), mono("a*b_c*"))
  expect_equal(html("Use `x~1~` *now*"), paste("Use", mono("x~1~"), "<em>now</em>"))
  expect_equal(html("`&beta;` and `<b>`"), paste(mono("&amp;beta;"), "and", mono("&lt;b&gt;")))
  # backticks in code, and in none
  expect_equal(html("`` a`b ``"), mono("a`b"))
  expect_equal(html("\\`a\\` and `b"), "`a` and `b")
  expect_equal(html("`- 2` `www.temple.edu`"), paste(mono("- 2"), mono("www.temple.edu")))
  expect_equal(html("<code>x</code>"), mono("x"))
  for (x in c("`a*b`", "`` a`b ``", "~~a~~ `~~b~~`", "`&beta;`")) {
    once <- label_markdown(x)
    expect_equal(label_markdown(once), once)
  }
  # messages show it as typed
  expect_equal(plain_label(label_markdown("Use `x_1 * 2`")), "Use x_1 * 2")
})

test_that("struck text becomes a span", {
  skip_if_not_installed("markdown")
  struck <- \(x) paste0("<span class=\"strikeout\">", x, "</span>")
  expect_equal(html("~~*a* b~~ c"), paste(struck("<em>a</em> b"), "c"))
  expect_equal(html("~~a~~b~~c~~"), paste0(struck("a"), "b", struck("c")))
  expect_equal(html("~~x~1~~~ y~2~"), html("<del>x~1~</del> y~2~"))
  expect_equal(html("<s>a</s> <sub>b</sub>"), paste(struck("a"), "<sub>b</sub>"))
  # its marks are not counted as text
  expect_false(text_slopes("~~12345~~"))
  expect_warning(
    textpath_label_names(data.frame(label = "~~a~~")),
    class = "ggdiagram_strikeout"
  )
})

test_that("lines go through struck text", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  ragg::agg_png(withr::local_tempfile(fileext = ".png"), 600, 400)
  withr::defer(grDevices::dev.off())
  lines_of <- function(o) {
    grid::grid.newpage()
    g <- ggplot2::layer_grob(ggdiagram() + o)[[1]]
    if (inherits(g, "richtext_grob")) {
      g <- g$children[[1]]
    }
    g <- grid::makeContent(grid::makeContext(g))
    lines <- Filter(\(k) inherits(k, "segments"), as.list(g$children))
    if (length(lines) == 0) {
      return(NULL)
    }
    pt <- \(u) grid::convertUnit(u, "pt", valueOnly = TRUE)
    l <- lines[[1]]
    list(
      from = pt(l$x0), to = pt(l$x1), y = as.numeric(l$y0), color = l$gp$col,
      words = label_words(g)
    )
  }
  at <- ob_point(0, 0)
  expect_null(lines_of(ob_label("a b", at)))
  # one line from the first struck word to the end of the last
  l <- lines_of(ob_label("a ~~b *c*~1~~~ d", at))
  x <- vapply(l$words, \(w) as.numeric(w$x), 1)
  expect_length(l$from, 1)
  expect_equal(l$from, x[2])
  expect_gt(l$to, x[4])
  expect_lt(l$to, x[5])
  # above the baseline, and below the top of the letters
  up <- l$y - as.numeric(l$words[[2]]$y)
  expect_gt(up, 0)
  expect_lt(up, l$words[[2]]$gp$fontsize / 2)
  # in the color of the text
  l <- lines_of(ob_label("~~a~~ b ~~<span style='color:red'>c</span>~~", at, color = "blue"))
  expect_length(l$from, 2)
  expect_equal(unname(l$color[2]), "red")
  expect_equal(grDevices::col2rgb(l$color[[1]])[, 1], grDevices::col2rgb("blue")[, 1])
  # wrapped text has a line for each of its lines
  long <- paste0("~~", strrep("word ", 80), "end~~")
  l <- lines_of(ob_label(long, at, text_width = 0.2))
  expect_gt(length(unique(round(l$y, 3))), 1)
  # with other work on the label
  expect_length(lines_of(ob_label("~~a~~", at, center_letters = TRUE))$from, 1)
})

test_that("a space between two styled pieces of text is as wide as others", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  ragg::agg_png(withr::local_tempfile(fileext = ".png"))
  withr::defer(grDevices::dev.off())
  width <- \(x) {
    g <- gridtext::richtext_grob(label_richtext(x))
    grid::convertWidth(grid::grobWidth(g), "pt", valueOnly = TRUE)
  }
  space <- width("a b") - width("ab")
  one <- list(
    c("**a** *b*", "**a***b*"),
    c("<b>a</b> <i>b</i>", "<b>a</b><i>b</i>"),
    c("x~1~ y~2~", "x~1~y~2~"),
    c("`a` *b*", "`a`*b*"),
    c("~~a~~ ~~b~~", "~~ab~~"),
    c("**a**\n*b*", "**a***b*"),
    c("<b>a</b>&nbsp;<i>b</i>", "<b>a</b><i>b</i>"),
    # and beside plain text, as before
    c("**a** b", "**a**b"),
    c("2 \\* *b*", "2 \\**b*"),
    c("**a** *b", "**a**\\*b"),
    c("**(a)** *(b)*", "<b>(a)</b><i>(b)</i>")
  )
  for (x in one) {
    expect_equal(width(x[1]) - width(x[2]), space, tolerance = 1e-3, info = x[1])
    # labels are prepared again to be measured
    once <- label_richtext(x[1])
    expect_equal(label_richtext(once), once)
    expect_no_match(plain_label(once), "\u00a0", fixed = TRUE)
  }
  # none is added at the start of a line
  expect_equal(width("**aa**<br> *b*"), width("**aa**<br>*b*"))
  expect_equal(width("**a**<br> *bb*"), width("**a**<br>*bb*"))
  # what markdown reads as emphasis does not change
  marked <- \(x) gsub("</?span>|\u00a0", "", markdown::mark(text = x))
  for (x in c("**(a)** *(b)*", "2 * *x* * 3", "a* *b", "_a_ __b__", "*a* **b *c* d**")) {
    expect_equal(marked(label_richtext(x)), marked(x))
  }
})
