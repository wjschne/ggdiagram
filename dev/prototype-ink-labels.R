# Prototype: labels centered on their visible letters (2026-12-23)
#
# ggtext centers every label on the font's ascent and descent, whatever its
# letters. gridtext draws a label as pieces of text, each with its baseline
# and font, and grid can measure how far a piece's letters reach above and
# below the baseline on the device being drawn on. So a label's pieces can be
# moved up or down as it is drawn, without its box moving.
#
# Rules tried (`ink_plot(p, rule)`):
#   none  as now
#   ink   the middle of everything visible, subscripts too
#   main  the middle of the letters of full size (subscripts are ignored)
#   font  the middle of a lowercase x-to-capital band, the same for all text
#         in the font, so that labels in a row keep a common baseline
#
# Run after devtools::load_all().

ink_measure <- function(g) {
  pt <- \(f) grid::convertHeight(f(g), "pt", valueOnly = TRUE)
  c(up = pt(grid::grobAscent), down = pt(grid::grobDescent))
}

# how far (pt) to move the pieces of one label up, along the label's own "up"
ink_shift <- function(pieces, center, rule) {
  is_text <- vapply(pieces, \(g) inherits(g, "text") && nzchar(trimws(g$label)), logical(1))
  words <- pieces[is_text]
  if (length(words) == 0) {
    return(0)
  }
  y <- vapply(words, \(g) grid::convertHeight(g$y, "pt", valueOnly = TRUE), numeric(1))
  size <- vapply(words, \(g) g$gp$fontsize %||% NA_real_, numeric(1))
  if (rule != "ink") {
    main <- size > max(size) - 0.01
    words <- words[main]
    y <- y[main]
  }
  if (rule == "font") {
    band <- \(g) {
      up <- \(ch) {
        g$label <- ch
        ink_measure(g)[["up"]]
      }
      (up("x") + up("H")) / 2
    }
    top <- y + vapply(words, band, numeric(1))
    bottom <- y
  } else {
    m <- vapply(words, ink_measure, numeric(2))
    top <- y + m["up", ]
    bottom <- y - m["down", ]
  }
  center - (max(top) + min(bottom)) / 2
}

ink_label <- function(g, rule) {
  if (inherits(g, "richtext_grob")) {
    # each child is one label: a gTree with its own (turned) viewport
    g$children[] <- lapply(g$children, \(k) {
      k$ink_rule <- rule
      class(k) <- c("ggdiagram_ink_label", class(k))
      k
    })
    return(g)
  }
  if (inherits(g, "textbox_grob")) {
    # wrapped text, which is made when it is drawn
    g$ink_rule <- rule
    class(g) <- c("ggdiagram_ink_box", class(g))
    return(g)
  }
  if (inherits(g, "gTree")) {
    g$children[] <- lapply(g$children, ink_label, rule = rule)
  }
  g
}

makeContent.ggdiagram_ink_label <- function(x) {
  # the label's box, from its corners, turned back to level
  a <- -(x$vp$angle %||% 0) * pi / 180
  center <- mean(x$yext) * cos(a) + mean(x$xext) * sin(a)
  d <- ink_shift(x$children, center, x$ink_rule)
  x$children[] <- lapply(x$children, \(g) {
    if (inherits(g, "text")) g$y <- g$y + grid::unit(d, "pt")
    g
  })
  x
}
makeContent.ggdiagram_ink_box <- function(x) {
  x <- NextMethod()
  # the box itself is a child, drawn (or invisible) behind the text
  is_box <- vapply(x$children, inherits, logical(1), c("roundrect", "rect"))
  if (!any(is_box)) {
    return(x)
  }
  b <- x$children[[which(is_box)[1]]]
  pt <- \(u, f) f(u, "pt", valueOnly = TRUE)
  center <- pt(b$y, grid::convertY) + pt(b$height, grid::convertHeight) * (0.5 - grid::resolveVJust(b$just, b$vjust))
  d <- ink_shift(x$children, center, x$ink_rule)
  x$children[] <- lapply(x$children, \(g) {
    if (inherits(g, "text")) g$y <- g$y + grid::unit(d, "pt")
    g
  })
  x
}
registerS3method("makeContent", "ggdiagram_ink_box", makeContent.ggdiagram_ink_box, envir = asNamespace("grid"))
registerS3method("makeContent", "ggdiagram_ink_label", makeContent.ggdiagram_ink_label, envir = asNamespace("grid"))

# every layer of labels in a plot, drawn by one of the rules
ink_plot <- function(p, rule) {
  if (rule == "none") {
    return(p)
  }
  p$layers <- lapply(p$layers, \(l) {
    if (inherits(l$geom, "GeomRichText")) {
      parent <- l$geom
      draw <- parent$draw_panel
      l$geom <- ggplot2::ggproto(NULL, parent, draw_panel = function(...) ink_label(draw(...), rule))
      l$geom$draw_panel <- local({
        f <- draw
        r <- rule
        out <- \(...) ink_label(f(...), r)
        formals(out) <- formals(environment(parent$draw_panel)$f)
        body(out) <- rlang::expr(ink_label((!!f)(!!!lapply(rlang::set_names(setdiff(names(formals(out)), "self")), as.name)), !!r))
        out
      })
    }
    l
  })
  p
}
