# Canaries for other packages' internals
#
# ggdiagram reads and changes the grobs that ggarrow and geomtextpath make,
# whose structure those packages do not promise to keep. Much of the code that
# does so gives up quietly (e.g., shaft_setbacks() returns 0 after an error),
# so that a plot is still drawn, and a change there would show only as a worse
# drawing. These tests use ggarrow and geomtextpath without ggdiagram's own
# geoms, so a failure here means that the other package changed, not that
# ggdiagram did. See "Dependencies on other packages' internals" in
# dev/ARCHITECTURE.md.

# These follow the installed version of another package, so they are run
# locally and on GitHub (every Monday, with the CRAN versions), not on CRAN.
skip_on_cran()

# Fails with what changed and which of ggdiagram's functions rely on it
expect_canary <- function(ok, package, fact, used_by) {
  expect(
    isTRUE(ok),
    paste0(
      package, " ", utils::packageVersion(package), " may have changed: ",
      fact, " is no longer so. Relied on by ", used_by, "."
    )
  )
}

# What a geom's draw_panel() takes. ggproto wraps the function it was given.
draw_panel_formals <- function(geom) {
  f <- geom$draw_panel
  as.list(formals(environment(f)$f %||% f))
}

# Default values as text, however the package's functions are referred to
default_text <- function(x) {
  vapply(x, \(v) gsub("[a-z]+::", "", paste(deparse(v), collapse = "")), character(1))
}

local_null_device <- function(env = parent.frame()) {
  grDevices::pdf(NULL, width = 7, height = 7)
  dev <- grDevices::dev.cur()
  withr::defer(grDevices::dev.off(dev), envir = env)
}

# Lines of 3 and 2 points
two_lines <- data.frame(
  x = c(0, 1, 2, 0, 2),
  y = c(0, 1, 0, 2, 2),
  id = c(1, 1, 1, 2, 2),
  label = "a label"
)

# ggarrow ----

arrow_grob <- function() {
  p <- ggplot2::ggplot(two_lines, ggplot2::aes(x, y, group = id)) +
    ggarrow::geom_arrow(
      arrow_fins = ggarrow::arrow_fins_feather(),
      resect_head = 2,
      resect_fins = 3
    )
  local_null_device()
  ggplot2::layer_grob(p)[[1]]
}

segment_grob <- function() {
  d <- data.frame(x = 0:1, y = 0, xend = 1:2, yend = 1)
  p <- ggplot2::ggplot(d) +
    ggarrow::geom_arrow_segment(ggplot2::aes(x = x, y = y, xend = xend, yend = yend))
  local_null_device()
  ggplot2::layer_grob(p)[[1]]
}

# A level arrow `length` mm long, that starts 10 mm from the left
level_arrow <- function(length, ...) {
  ggarrow::grob_arrow(
    x = grid::unit(c(10, 10 + length), "mm"),
    y = grid::unit(c(50, 50), "mm"),
    shaft_width = grid::unit(1, "mm"),
    ...
  )
}

# The left and right ends of what is drawn, in mm, or `NULL` if nothing is
drawn_ends <- function(g) {
  poly <- grid::makeContent(g)$children[[1]]
  if (inherits(poly, "zeroGrob")) {
    return(NULL)
  }
  range(grid::convertX(poly$x, "mm", valueOnly = TRUE))
}

test_that("ggarrow's geoms make an arrow_path grob", {
  for (g in list(arrow_grob(), segment_grob())) {
    expect_canary(
      inherits(g, "arrow_path") && inherits(g, "gTree"),
      "ggarrow", "that its geoms return one gTree of class `arrow_path`",
      "mark_lines(), wave_lines(), check_short_arrows(), gradient_arrows(), label_end_resect(), and page_bend_grob()"
    )
  }
  expect_canary(
    is.function(utils::getS3method("makeContent", "arrow_path", optional = TRUE, envir = asNamespace("ggarrow"))),
    "ggarrow", "that arrows are built by makeContent() when they are drawn",
    "every makeContent() method that changes an arrow first"
  )
})

test_that("an arrow_path has the fields ggdiagram reads", {
  used <- c(
    "x", "y", "id_rle", "arrow_head", "arrow_fins", "shaft_width",
    "length_head", "length_fins", "justify", "resect", "force_arrow", "gp"
  )
  for (g in list(arrow_grob(), segment_grob())) {
    for (nm in used) {
      expect_canary(
        nm %in% names(g),
        "ggarrow", paste0("that an `arrow_path` grob has the field `", nm, "`"),
        "shaft_setbacks(), find_short_arrows(), and the makeContent() methods for arrows"
      )
    }
  }
})

test_that("an arrow_path's fields hold what ggdiagram takes them for", {
  g <- arrow_grob()
  expect_canary(
    identical(as.integer(vctrs::field(g$id_rle, "length")), c(3L, 2L)),
    "ggarrow", "that `id_rle` is a run-length vector with the points of each line",
    "every makeContent() method for arrows"
  )
  expect_canary(
    grid::is.unit(g$x) && grid::is.unit(g$y) && length(g$x) == 5 && length(g$y) == 5,
    "ggarrow", "that `x` and `y` are units with one value for each point",
    "every makeContent() method for arrows"
  )
  expect_canary(
    grid::is.unit(g$shaft_width) && length(g$shaft_width) == 5,
    "ggarrow", "that `shaft_width` is a unit with one value for each point",
    "shaft_setbacks() and makeContent.ggdiagram_wave()"
  )
  local_null_device()
  mm <- \(u) grid::convertWidth(u, "mm", valueOnly = TRUE)
  expect_canary(
    setequal(names(g$resect), c("head", "fins")) &&
      isTRUE(all.equal(mm(g$resect$head), c(2, 2))) &&
      isTRUE(all.equal(mm(g$resect$fins), c(3, 3))),
    "ggarrow", "that `resect` is a list of `head` and `fins`, one length for each line",
    "label_end_resect(), shaft_setbacks(), and makeContent.ggdiagram_marked()"
  )
  expect_canary(
    length(g$gp$fill) == 2 && all(is.na(g$gp$col)),
    "ggarrow", "that a line's color is the `fill` of its `gp`, one for each line",
    "makeContent.ggdiagram_marked() and makeContent.ggdiagram_gradient_arrow()"
  )
})

test_that("ggarrow draws all of a layer's arrows as one path grob", {
  local_null_device()
  arrows <- list(
    level_arrow(60),
    ggarrow::grob_arrow(
      x = grid::unit(c(10, 60, 10, 60), "mm"),
      y = grid::unit(c(20, 20, 50, 50), "mm"),
      id = c(1, 1, 2, 2),
      shaft_width = grid::unit(1, "mm"),
      arrow_head = ggarrow::arrow_head_wings()
    )
  )
  for (i in 1:2) {
    kids <- grid::makeContent(arrows[[i]])$children
    expect_canary(
      length(kids) == 1 && inherits(kids[[1]], "pathgrob"),
      "ggarrow", "that a drawn `arrow_path` has one child, a `pathgrob`",
      "makeContent.ggdiagram_gradient_arrow() (gradients would not be drawn)"
    )
    expect_canary(
      length(kids[[1]]$pathId.lengths %||% 1) == i,
      "ggarrow", "that `pathId.lengths` of the drawn path has one value for each arrow",
      "makeContent.ggdiagram_gradient_arrow()"
    )
  }
})

test_that("ggarrow cuts arrows back by `resect`, from the end each is for", {
  local_null_device()
  g <- level_arrow(60)
  g$resect <- list(head = grid::unit(5, "mm"), fins = grid::unit(12, "mm"))
  expect_canary(
    isTRUE(all.equal(drawn_ends(g), c(22, 65), tolerance = 1e-4)),
    "ggarrow", "that changing `resect` in the grob moves the drawn ends by that much",
    "label_end_resect()"
  )
})

test_that("ggarrow leaves out an arrow when ggdiagram expects it to", {
  local_null_device()
  heads <- list(
    wings = ggarrow::arrow_head_wings(),
    line = ggarrow::arrow_head_line(),
    minimal = ggarrow::arrow_head_minimal(90)
  )
  for (nm in names(heads)) {
    g <- level_arrow(60, arrow_head = heads[[nm]], length_head = grid::unit(8, "mm"))
    g$resect$head <- grid::unit(3, "mm")
    # how much of the line the arrowhead and `resect` take, by ggdiagram's copy
    # of ggarrow's rules
    cut <- shaft_setbacks(g, 1, 1, 2)[["end"]]
    # a length just over it is drawn, and one just under it is not
    drawn <- vapply(cut * c(0.98, 1.02), \(len) {
      g$x <- grid::unit(c(10, 10 + len), "mm")
      !is.null(drawn_ends(g))
    }, logical(1))
    expect_canary(
      cut >= 3 && identical(drawn, c(FALSE, TRUE)),
      "ggarrow", paste0("how much of a line an arrowhead (", nm, ") takes"),
      "ornament_setback(), shaft_setbacks(), and line_used_up()"
    )
  }
})

test_that("ggdiagram's arrow geoms take every argument of ggarrow's", {
  pairs <- list(
    list(ggarrow::GeomArrow, GeomArrowGradient, "GeomArrow"),
    list(ggarrow::GeomArrowSegment, GeomArrowSegmentGradient, "GeomArrowSegment")
  )
  for (p in pairs) {
    theirs <- draw_panel_formals(p[[1]])
    ours <- draw_panel_formals(p[[2]])
    copy <- paste0(p[[3]], "Gradient")
    # ggplot2 passes only the arguments that draw_panel() names
    new <- setdiff(names(theirs), names(ours))
    expect_canary(
      length(theirs) > 5 && length(new) == 0,
      "ggarrow",
      paste0(
        "that ", p[[3]], "$draw_panel() has only the arguments ggdiagram copied (new: ",
        paste(new, collapse = ", "), ")"
      ),
      paste0(copy, ", which must list it too")
    )
    # an argument they dropped would be an error or be ignored
    passed <- setdiff(
      names(ours),
      c("gradient", "stops", "space", "label_ends", "page_bend", "mark")
    )
    gone <- setdiff(passed, names(theirs))
    expect_canary(
      length(gone) == 0,
      "ggarrow",
      paste0(
        "that ", p[[3]], "$draw_panel() has every argument ggdiagram passes (gone: ",
        paste(gone, collapse = ", "), ")"
      ),
      copy
    )
    both <- intersect(names(theirs), names(ours))
    differ <- both[default_text(theirs[both]) != default_text(ours[both])]
    expect_canary(
      length(differ) == 0,
      "ggarrow",
      paste0(
        "that ", p[[3]], "$draw_panel() has the defaults ggdiagram copied (changed: ",
        paste(differ, collapse = ", "), ")"
      ),
      copy
    )
  }
})

test_that("ggarrow's geoms have the default aesthetics ggdiagram reads", {
  for (geom in list(ggarrow::GeomArrow, ggarrow::GeomArrowSegment)) {
    for (nm in c("colour", "linewidth", "linetype", "alpha", "stroke_width")) {
      expect_canary(
        nm %in% names(geom$default_aes),
        "ggarrow", paste0("that ", class(geom)[1], " has the default aesthetic `", nm, "`"),
        "get_tibble_defaults() of lines"
      )
    }
  }
})

# geomtextpath ----

labelpath_grob <- function() {
  p <- ggplot2::ggplot(two_lines, ggplot2::aes(x, y, group = id, label = label)) +
    geomtextpath::geom_labelpath(rich = TRUE, text_only = TRUE, linetype = 0)
  local_null_device()
  ggplot2::layer_grob(p)[[1]]
}

test_that("geomtextpath keeps the line of a label where ggdiagram bends it", {
  g <- labelpath_grob()
  expect_canary(
    inherits(g, "labelpath") && inherits(g, "gTree"),
    "geomtextpath", "that geom_labelpath() returns one gTree of class `labelpath`",
    "page_bend_grob()"
  )
  expect_canary(
    is.data.frame(g$textpath$data),
    "geomtextpath", "that a `labelpath` grob has its lines in `textpath$data`",
    "makeContent.ggdiagram_page_bend()"
  )
  d <- g$textpath$data
  expect_canary(
    all(c("x", "y", "line_x", "line_y", "id") %in% names(d)),
    "geomtextpath", "that `textpath$data` has `x`, `y`, `line_x`, `line_y`, and `id`",
    "makeContent.ggdiagram_page_bend()"
  )
  expect_canary(
    all(vapply(d[c("x", "y", "line_x", "line_y")], grid::is.unit, logical(1))) &&
      identical(as.integer(table(d$id)), c(3L, 2L)),
    "geomtextpath", "that `textpath$data` has units, with a row for each point of each line",
    "makeContent.ggdiagram_page_bend()"
  )
})

test_that("geomtextpath draws text where the grob's line has been moved to", {
  local_null_device()
  text_y <- function(g) {
    kids <- Filter(\(k) inherits(k, "text"), as.list(grid::makeContent(g)$children))
    unlist(lapply(kids, \(k) grid::convertY(k$y, "mm", valueOnly = TRUE)), use.names = FALSE)
  }
  before <- labelpath_grob()
  after <- before
  moved <- grid::unit(
    grid::convertY(before$textpath$data$y, "mm", valueOnly = TRUE) + 10,
    "mm"
  )
  after$textpath$data$y <- after$textpath$data$line_y <- moved
  expect_canary(
    length(text_y(before)) > 0 &&
      isTRUE(all.equal(text_y(after), text_y(before) + 10, tolerance = 1e-4)),
    "geomtextpath", "that text follows `y` and `line_y` of `textpath$data`",
    "makeContent.ggdiagram_page_bend()"
  )
})

test_that("ggdiagram's geom for text on a curve takes every argument of geomtextpath's", {
  theirs <- draw_panel_formals(geomtextpath::GeomLabelpath)
  ours <- draw_panel_formals(GeomBentLabelpath)
  differ <- union(
    setdiff(names(theirs), names(ours)),
    setdiff(names(ours), c(names(theirs), "self", "page_bend"))
  )
  expect_canary(
    length(theirs) > 5 && length(differ) == 0,
    "geomtextpath",
    paste0(
      "that GeomLabelpath$draw_panel() has the arguments ggdiagram copied (differ: ",
      paste(differ, collapse = ", "), ")"
    ),
    "GeomBentLabelpath"
  )
  both <- intersect(names(theirs), names(ours))
  changed <- both[default_text(theirs[both]) != default_text(ours[both])]
  expect_canary(
    length(changed) == 0,
    "geomtextpath",
    paste0(
      "that GeomLabelpath$draw_panel() has the defaults ggdiagram copied (changed: ",
      paste(changed, collapse = ", "), ")"
    ),
    "GeomBentLabelpath"
  )
})

test_that("geomtextpath has the names of label styles ggdiagram renames to", {
  for (nm in c("boxcolour", "boxlinewidth", "textcolour")) {
    expect_canary(
      nm %in% names(geomtextpath::GeomLabelpath$default_aes),
      "geomtextpath", paste0("that GeomLabelpath has the aesthetic `", nm, "`"),
      "textpath_label_names()"
    )
  }
})
