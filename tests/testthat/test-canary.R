# Canaries for other packages' internals
#
# ggdiagram reads and changes the grobs that ggarrow, geomtextpath, ggforce,
# and gridtext (which draws ggtext's labels) make, whose structure those packages do not promise to keep. Much of the code that
# does so gives up quietly (e.g., shaft_setbacks() returns 0 after an error),
# so that a plot is still drawn, and a change there would show only as a worse
# drawing. These tests use the other packages without ggdiagram's own geoms, so a failure here means that the other package changed, not that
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

# ggforce ----

# A square and a triangle, 1 to 3 on each side of a 4 by 4 panel
two_shapes <- data.frame(
  x = c(1, 3, 3, 1, 1, 3, 2),
  y = c(1, 1, 3, 3, 1, 1, 3),
  id = c(1, 1, 1, 1, 2, 2, 2)
)

shape_grob <- function(...) {
  p <- ggplot2::ggplot(two_shapes, ggplot2::aes(x, y, group = id)) +
    ggforce::geom_shape(...)
  ggplot2::layer_grob(p)[[1]]
}

test_that("ggforce's shapes have the fields ggdiagram reads", {
  local_null_device()
  radius <- grid::unit(2, "mm")
  g <- shape_grob(radius = radius)
  expect_canary(
    inherits(g, "shape"),
    "ggforce", "that geom_shape() with a radius returns one grob of class `shape`",
    "GeomShapeDiagram, makeContent.ggdiagram_shape(), and shade_grob()"
  )
  expect_canary(
    all(vapply(g[c("x", "y", "expand", "radius")], grid::is.unit, logical(1))) &&
      identical(as.integer(table(g$id)), c(4L, 3L)),
    "ggforce",
    "that a `shape` grob has `x`, `y`, `expand`, and `radius` as units, and an `id` for each point",
    "makeContent.ggdiagram_shape()"
  )
  expect_canary(
    isTRUE(all.equal(grid::convertWidth(g$radius, "mm", valueOnly = TRUE), 2)) &&
      isTRUE(all.equal(grid::convertWidth(g$expand, "mm", valueOnly = TRUE), 0)),
    "ggforce", "that a radius given as a unit reaches the grob unchanged",
    "GeomShapeDiagram, which gives it one"
  )
  expect_canary(
    inherits(shape_grob(), "polygon"),
    "ggforce", "that geom_shape() with no radius returns a polygon grob",
    "shade_grob()"
  )
})

test_that("ggforce's shapes become polygons when they are drawn", {
  local_null_device()
  # so that the grob's native units are shares of the page
  grid::pushViewport(grid::viewport())
  g <- grid::makeContent(shape_grob(expand = grid::unit(2, "mm")))
  expect_canary(
    inherits(g, "polygon") && length(g$id) == length(g$x) &&
      length(g$x) == length(g$y) && length(unique(g$id)) == 2,
    "ggforce", "that makeContent() makes a `shape` a polygon with an `id` for each point",
    "makeContent.ggdiagram_shape() and makeContent.ggdiagram_fill()"
  )
  g <- shape_grob(radius = grid::unit(2, "mm"))
  square <- \(g) range(grid::convertX(g$x[g$id == 1], "mm", valueOnly = TRUE))
  before <- square(g)
  after <- square(grid::makeContent(g))
  expect_canary(
    isTRUE(all.equal(after, before, tolerance = 0.01)),
    "ggforce", "that a radius rounds corners without changing the size of a shape",
    "makeContent.ggdiagram_shape(), which rounds them the same way"
  )
})

test_that("GeomShape has the arguments ggdiagram passes", {
  args <- names(draw_panel_formals(ggforce::GeomShape))
  known <- c("data", "panel_params", "coord", "expand", "radius")
  expect_canary(
    setequal(setdiff(args, "self"), known),
    "ggforce",
    paste0(
      "that GeomShape$draw_panel() has the arguments ggdiagram copied (differ: ",
      paste(c(setdiff(known, args), setdiff(args, c("self", known))), collapse = ", "), ")"
    ),
    "GeomShapeDiagram, which must list any it has"
  )
})

test_that("ggforce's geoms have the classes and default aesthetics ggdiagram reads", {
  expect_canary(
    inherits(ggforce::geom_shape()$geom, "GeomShape"),
    "ggforce", "that geom_shape() draws with GeomShape",
    "geom_shape_diagram() and check_diagram()"
  )
  for (nm in c("geom_circle", "geom_ellipse")) {
    expect_canary(
      inherits(getExportedValue("ggforce", nm)()$geom, "GeomCircle"),
      "ggforce", paste0("that ", nm, "() draws with GeomCircle"),
      "get_tibble_defaults() of circles and ellipses, geoms_with_defaults(), and check_diagram()"
    )
  }
  for (geom in list(ggforce::GeomShape, ggforce::GeomCircle)) {
    for (nm in c("colour", "fill", "linewidth", "linetype", "alpha")) {
      expect_canary(
        nm %in% names(geom$default_aes),
        "ggforce", paste0("that ", class(geom)[1], " has the default aesthetic `", nm, "`"),
        "get_tibble_defaults() of closed shapes"
      )
    }
  }
})

test_that("ggforce's circles and ellipses are the outlines ggdiagram expects", {
  circle <- ggplot2::layer_data(
    ggplot2::ggplot() +
      ggforce::geom_circle(ggplot2::aes(x0 = c(1, 9), y0 = 2, r = c(3, 1)), n = 360)
  )
  # (groups are text, e.g., "-1.1")
  which_circle <- match(circle$group, unique(circle$group))
  center <- c(1, 9)[which_circle]
  expect_canary(
    max(which_circle) == 2 &&
      isTRUE(all.equal(
        sqrt((circle$x - center)^2 + (circle$y - 2)^2),
        c(3, 1)[which_circle]
      )),
    "ggforce", "that geom_circle() gives each circle's outline as `x` and `y`, by `group`",
    "check_diagram() and shade_layer()"
  )
  ellipse <- ggplot2::layer_data(
    ggplot2::ggplot() +
      ggforce::geom_ellipse(
        ggplot2::aes(x0 = 0, y0 = 0, a = 3, b = 1, angle = pi / 2, m1 = 2, m2 = 2),
        n = 360
      )
  )
  expect_canary(
    isTRUE(all.equal(range(ellipse$x), c(-1, 1), tolerance = 1e-3)) &&
      isTRUE(all.equal(range(ellipse$y), c(-3, 3), tolerance = 1e-3)),
    "ggforce", "that geom_ellipse() takes `angle` in radians and half-widths `a` and `b`",
    "as.geom() of ellipses"
  )
})

# ggtext ----

test_that("ggtext draws labels with gridtext, as ggdiagram does", {
  local_null_device()
  p <- ggplot2::ggplot(two_lines, ggplot2::aes(x, y, label = label)) +
    ggtext::geom_richtext()
  expect_canary(
    inherits(p@layers[[1]]$geom, "GeomRichText"),
    "ggtext", "that geom_richtext() draws with GeomRichText",
    "geom_label_text(), check_diagram(), and geoms_with_defaults()"
  )
  expect_canary(
    inherits(ggplot2::layer_grob(p)[[1]], "richtext_grob"),
    "ggtext", "that GeomRichText returns one `richtext_grob`",
    "GeomLabelText, which makes them itself"
  )
})

test_that("ggdiagram's geom for labels takes every argument of ggtext's", {
  theirs <- draw_panel_formals(ggtext::GeomRichText)
  ours <- draw_panel_formals(GeomLabelText)
  differ <- union(
    setdiff(names(theirs), c("self", names(ours))),
    setdiff(
      names(ours),
      c(names(theirs), "text_width", "halign", "box_width", "outlines", "center_letters")
    )
  )
  expect_canary(
    length(theirs) > 5 && length(differ) == 0,
    "ggtext",
    paste0(
      "that GeomRichText$draw_panel() has the arguments ggdiagram copied (differ: ",
      paste(differ, collapse = ", "), ")"
    ),
    "GeomLabelText"
  )
  both <- intersect(names(theirs), names(ours))
  changed <- both[default_text(theirs[both]) != default_text(ours[both])]
  expect_canary(
    length(changed) == 0,
    "ggtext",
    paste0(
      "that GeomRichText$draw_panel() has the defaults ggdiagram copied (changed: ",
      paste(changed, collapse = ", "), ")"
    ),
    "GeomLabelText"
  )
})

test_that("ggtext's geom has the default aesthetics ggdiagram reads", {
  defaults <- ggtext::GeomRichText$default_aes
  for (nm in c("colour", "fill", "alpha", "angle", "label.size", "label.colour", "text.colour")) {
    expect_canary(
      nm %in% names(defaults),
      "ggtext", paste0("that GeomRichText has the default aesthetic `", nm, "`"),
      "get_tibble_defaults() of labels and GeomLabelText"
    )
  }
  # a default that refers to the theme would be passed over
  for (nm in c("size", "family", "fontface", "lineheight", "hjust", "vjust")) {
    expect_canary(
      is.numeric(defaults[[nm]]) || is.character(defaults[[nm]]),
      "ggtext", paste0("that GeomRichText's default `", nm, "` is a plain value"),
      "label_boxes_mm() and label_size_mm()"
    )
  }
})

# gridtext ----

# A label of two words, 2 mm of padding, and a box, turned by `rot`
rich_grob <- function(rot = 0, padding = 2, text = "Hop *by*") {
  gridtext::richtext_grob(
    text,
    x = grid::unit(50, "mm"),
    y = grid::unit(60, "mm"),
    rot = rot,
    padding = grid::unit(rep(padding, 4), "mm"),
    box_gp = grid::gpar(col = "black")
  )
}

wrapped_grob <- function(padding = 2, margin = 3) {
  gridtext::textbox_grob(
    "alpha beta gamma delta",
    width = grid::unit(30, "mm"),
    padding = grid::unit(rep(padding, 4), "mm"),
    margin = grid::unit(rep(margin, 4), "mm"),
    box_gp = grid::gpar(col = "black")
  )
}

grob_size <- function(g) {
  c(
    grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
    grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
  )
}

words_of <- function(g) {
  Filter(\(k) inherits(k, "text") && nzchar(trimws(k$label)), as.list(g$children))
}

is_box <- function(g) inherits(g, c("rect", "roundrect"))

test_that("gridtext's grobs take the arguments ggdiagram gives", {
  used <- c(
    "x", "y", "hjust", "vjust", "halign", "padding", "margin", "r", "gp", "box_gp"
  )
  for (nm in c("richtext_grob", "textbox_grob")) {
    more <- if (nm == "richtext_grob") "rot" else c("width", "vp")
    gone <- setdiff(c(used, more), names(formals(getExportedValue("gridtext", nm))))
    expect_canary(
      length(gone) == 0,
      "gridtext",
      paste0("that ", nm, "() has every argument ggdiagram gives (gone: ", paste(gone, collapse = ", "), ")"),
      "GeomLabelText, wrapped_label_grob(), label_size_mm(), and label_boxes_mm()"
    )
  }
})

test_that("gridtext gives the size of a label's box, with its padding", {
  local_null_device()
  expect_canary(
    isTRUE(all.equal(
      grob_size(rich_grob(padding = 5)) - grob_size(rich_grob(padding = 2)),
      c(6, 6)
    )),
    "gridtext", "that the size of a `richtext_grob` is that of its box, padding included",
    "label_boxes_mm(), label_size_mm(), and connectors that end at labels"
  )
  expect_canary(
    isTRUE(all.equal(grob_size(wrapped_grob())[1], 30)) &&
      grob_size(wrapped_grob())[2] > grob_size(rich_grob(padding = 5))[2],
    "gridtext",
    "that a `textbox_grob` is as wide as `width`, padding and margin included, and as tall as its lines",
    "wrapped_label_grob() and label_boxes_mm()"
  )
})

test_that("a richtext_grob has a child for each label, as ggdiagram centers them", {
  local_null_device()
  g <- gridtext::richtext_grob(c("one", "two"), y = grid::unit(1:2, "cm"))
  expect_canary(
    inherits(g, "richtext_grob") && length(g$children) == 2 &&
      all(vapply(g$children, inherits, logical(1), "gTree")),
    "gridtext", "that a `richtext_grob` has a gTree for each label",
    "center_on_letters()"
  )
  used_by <- "move_to_letters(), which leaves the text where it was after an error"
  for (rot in c(0, 30)) {
    child <- grid::makeContent(rich_grob(rot)$children[[1]])
    expect_canary(
      identical(as.numeric(child$vp$angle), as.numeric(rot)),
      "gridtext", "that a label is drawn in a viewport turned by `rot`", used_by
    )
    expect_canary(
      is.numeric(child$xext) && is.numeric(child$yext) && length(child$yext) == 4,
      "gridtext", "that a label has the corners of its box in `xext` and `yext`", used_by
    )
    words <- words_of(child)
    expect_canary(
      identical(unname(vapply(words, \(k) k$label, "")), c("Hop", "by")) &&
        all(vapply(words, \(k) grid::is.unit(k$x) && grid::is.unit(k$y), logical(1))),
      "gridtext", "that each word is a text grob with its `label`, `x`, and `y`", used_by
    )
    # the corners, turned back to level, against the box that is drawn
    box <- Filter(is_box, as.list(child$children))[[1]]
    a <- rot / 180
    middle <- mean(child$yext) * cospi(a) - mean(child$xext) * sinpi(a)
    drawn <- grid::convertY(box$y, "pt", valueOnly = TRUE) +
      grid::convertHeight(box$height, "pt", valueOnly = TRUE) *
        (0.5 - grid::resolveVJust(box$just, box$vjust))
    expect_canary(
      isTRUE(all.equal(middle, drawn, tolerance = 1e-4)) || abs(middle - drawn) < 0.01,
      "gridtext", "that `xext` and `yext` are points (1/72 in) from the label's point, in its viewport",
      used_by
    )
  }
})

test_that("a textbox_grob has its box and words when drawn, as ggdiagram reads them", {
  local_null_device()
  g <- wrapped_grob()
  used_by <- "move_to_letters() and makeContent.ggdiagram_label_check(), which do nothing after an error"
  expect_canary(
    inherits(g, "textbox_grob") && is.null(g$yext) &&
      is.numeric(g$hjust) && is.numeric(g$vjust) && is.character(g$name),
    "gridtext", "that a `textbox_grob` has `hjust`, `vjust`, and `name`, and no `yext`", used_by
  )
  drawn <- grid::makeContent(grid::makeContext(g))
  box <- Filter(is_box, as.list(drawn$children))
  expect_canary(
    length(box) == 1 && all(c("y", "height", "just") %in% names(box[[1]])),
    "gridtext", "that a wrapped label's box is one of its children", used_by
  )
  expect_canary(
    isTRUE(all.equal(
      grid::convertHeight(box[[1]]$height, "mm", valueOnly = TRUE),
      grob_size(g)[2] - 6
    )),
    "gridtext", "that a wrapped label's box is drawn inside its margin", used_by
  )
  words <- words_of(drawn)
  y <- vapply(words, \(k) grid::convertY(k$y, "pt", valueOnly = TRUE), numeric(1))
  expect_canary(
    identical(unname(vapply(words, \(k) k$label, "")), c("alpha", "beta", "gamma", "delta")) &&
      length(unique(round(y, 3))) > 1,
    "gridtext", "that wrapped text is a text grob for each word, placed line by line", used_by
  )
})

test_that("gridtext reads the text ggdiagram gives it", {
  local_null_device()
  words <- \(text) unname(vapply(words_of(rich_grob(text = text)$children[[1]]), \(k) k$label, ""))
  used_by <- "label_markdown(), label_as_typed(), and label_richtext()"
  expect_canary(
    identical(words("x<sub>1</sub><sup>2</sup>"), c("x", "1", "2")),
    "gridtext", "that <sub> and <sup> are drawn", used_by
  )
  expect_canary(
    identical(paste(words("a<span>@</span>b.c"), collapse = ""), "a@b.c"),
    "gridtext", "that <span> is drawn", used_by
  )
  expect_canary(
    identical(words("1\\. A \\+ \\# b"), c("1.", "A", "+", "#", "b")),
    "gridtext", "that escaped marks are drawn as typed", used_by
  )
  width <- \(text) grob_size(rich_grob(text = text))[1]
  expect_canary(
    width("*n*&#32;= 3") > width("*n*= 3") + 0.5,
    "gridtext", "that `&#32;` beside italic text is drawn as a space", used_by
  )
  expect_canary(
    abs(width("<b>a</b><span>\u00a0 </span><i>b</i>") - width("<b>a</b><i>b</i>") - width("a b") + width("ab")) < 0.01,
    "gridtext", "that a nonbreaking space and a space in a tag are drawn as one space", used_by
  )
})

test_that("gridtext draws spans, and says which color their words have", {
  local_null_device()
  words <- words_of(rich_grob(
    text = "a <span class=\"strikeout\">*b* c</span> <span style=\"color:#000002;font-family:mono\">d</span>"
  )$children[[1]])
  used_by <- "label_spans() and struck_words()"
  expect_canary(
    identical(unname(vapply(words, \(k) k$label, "")), c("a", "b", "c", "d")),
    "gridtext", "that spans with a class are drawn, and words are in order", used_by
  )
  expect_canary(
    identical(as.character(words[[4]]$gp$col), "#000002") &&
      identical(words[[4]]$gp$fontfamily, "mono"),
    "gridtext", "that the text grob of a word has the color and font of its span", used_by
  )
})
