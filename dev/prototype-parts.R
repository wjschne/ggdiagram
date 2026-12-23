# Prototype: boxes divided into parts (TikZ `rectangle split`)
#
# `parts_box()` returns an `ob_group()`, so the box is moved, turned, resized,
# placed, and connected as one, and `box["id"]` is a part, an ordinary
# rectangle with its own compass points. Members, in drawing order:
#   card      the whole box, rounded, without a line (the group's frame)
#   fills     the fills of parts at rounded corners, `"<id> fill"`
#   parts     rectangles without lines, with the text
#   dividers  segments between parts, `"<id> divider"`
#   outline   the whole box's line, over the fills
#
# Findings (2026-12-22):
# - No new class is needed: a function that returns an ob_group() can be
#   moved, turned, resized, reflected, stretched, placed, and connected, as a
#   whole or by one part (`connect(box["id"], other)`). About 0.2 s a box.
# - Parts can be split the other way (tables with columns, records). A split
#   part is a group in the group, so a whole row can be connected.
# - Heights follow the number of lines (`<br>`), not the text as drawn: its
#   size in mm is not known until then. Text that wraps by itself needs a
#   `height` or `size`; text that does not fit gives the usual warning.
# - A part needs a line color, though its line is not drawn. With `color = NA`
#   a connector takes the part's fill, and fades out toward a white part.
# - Weak spot: rounded corners. Rectangles have one radius for all corners, so
#   the fills of the end parts are separate polygons. A fill changed later
#   (`box["a"]@fill <- "gold"`) sticks out past the rounded corners. If
#   ob_rectangle() took a radius for each corner, each part could carry its own
#   fill and line, and the card, fills, and outline here would not be needed.
#
# Run with devtools::load_all(), then source this file for the functions, or
# set `parts_demo <- TRUE` first for the figures as well.

#' @param parts text of the parts, from the top down: a character vector or a
#'   list. Names are the parts' ids. An element of a list can be an ob_label()
#'   (for its own style) or a list, which splits that part the other way.
#' @param width,height size of the box. Without a `height`, each part is as
#'   tall as its lines of text (`line_height`, plus `part_sep`).
#' @param size relative sizes of the parts, along the split. NULL: by lines of
#'   text when parts are stacked, and equal when they are side by side.
#' @param where the direction in which the parts follow each other
#' @param fill,halign one value, or one for each part
parts_box <- function(
  parts,
  center = ob_point(0, 0),
  width = 3,
  height = NULL,
  size = NULL,
  where = c("below", "right"),
  line_height = 0.4,
  part_sep = 0.3,
  vertex_radius = 0,
  fill = NA,
  color = "black",
  linewidth = 0.5,
  halign = "center",
  id = character(0),
  ...
) {
  where <- rlang::arg_match(where)
  if (is.null(height)) {
    height <- sum(parts_heights(parts, where, line_height, part_sep))
  }
  corners <- c(nw = TRUE, ne = TRUE, se = TRUE, sw = TRUE)
  made <- parts_split(
    parts, center@x - width / 2, center@y + height / 2, width, height,
    where, size, corners, rep_len(fill, length(parts)),
    rep_len(halign, length(parts)),
    list(
      r = min(vertex_radius, width / 2, height / 2), color = color,
      linewidth = linewidth, line_height = line_height, part_sep = part_sep,
      dots = rlang::list2(...)
    )
  )
  whole <- \(...) {
    ob_rectangle(
      ob_point(center@x, center@y), width = width, height = height,
      vertex_radius = vertex_radius, ...
    )
  }
  ob_group(
    whole(color = NA, fill = NA, id = "card"),
    made$fills, made$parts, made$dividers,
    whole(color = color, fill = NA, linewidth = linewidth, id = "outline"),
    id = id
  )
}

# lines of text in a part, or the tallest of the parts beside each other
parts_lines <- function(x) {
  x <- if (S7::S7_inherits(x, ob_label)) x@label else as.character(x)
  if (is.na(x) || !nzchar(x)) return(1)
  lengths(regmatches(x, gregexpr("<br ?/?>|\n", x))) + 1
}

# height of each part, or of the row if the parts are side by side
parts_heights <- function(parts, where, line_height, part_sep) {
  h <- vapply(parts, \(p) {
    if (rlang::is_bare_list(p)) {
      sum(parts_heights(p, parts_across(where), line_height, part_sep))
    } else {
      parts_lines(p) * line_height + part_sep
    }
  }, 1)
  if (where == "below") h else max(h)
}

parts_across <- function(where) if (where == "below") "right" else "below"

# parts of one box, whose upper left corner is (x, y)
parts_split <- function(parts, x, y, w, h, where, size, corners, fill, halign, s) {
  k <- length(parts)
  if (is.null(size)) {
    size <- if (where == "below") {
      parts_heights(parts, where, s$line_height, s$part_sep)
    } else {
      rep(1, k)
    }
  }
  stopifnot(length(size) == k, all(size > 0))
  size <- unname(size) / sum(size)
  before <- c(0, cumsum(size))[seq_len(k)]
  ids <- rlang::names2(parts)
  out <- list(fills = list(), parts = list(), dividers = list())
  for (i in seq_len(k)) {
    first <- i == 1
    last <- i == k
    if (where == "below") {
      b <- c(x, y - before[i] * h, w, size[i] * h)
      keep <- c(nw = first, ne = first, se = last, sw = last)
    } else {
      b <- c(x + before[i] * w, y, size[i] * w, h)
      keep <- c(nw = first, ne = last, se = last, sw = first)
    }
    round <- corners & keep
    p <- parts[[i]]
    part_id <- if (nzchar(ids[i])) ids[i] else character(0)
    if (!first) {
      a <- ob_point(b[1], b[2])
      z <- if (where == "below") ob_point(b[1] + b[3], b[2]) else ob_point(b[1], b[2] - b[4])
      out$dividers <- c(out$dividers, ob_segment(
        a, z, color = s$color, linewidth = s$linewidth,
        id = if (length(part_id)) paste(part_id, "divider") else character(0)
      ))
    }
    curved <- s$r > 0 && any(round) && !is.na(fill[i])
    if (curved) {
      out$fills <- c(out$fills, ob_polygon(
        parts_outline(b, round, s$r), fill = fill[i], color = NA,
        id = if (length(part_id)) paste(part_id, "fill") else character(0)
      ))
    }
    if (rlang::is_bare_list(p)) {
      inner <- parts_split(
        p, b[1], b[2], b[3], b[4], parts_across(where), NULL, round,
        # a part already filled at its corners stays behind its own parts
        rep(if (curved) NA else fill[i], length(p)), rep(halign[i], length(p)), s
      )
      # a split part is a group in the group, so that it too can be connected
      out$fills <- c(out$fills, inner$fills)
      out$parts <- c(out$parts, ob_group(inner$parts, inner$dividers, id = part_id))
      next
    }
    if (!S7::S7_inherits(p, ob_label)) {
      p <- rlang::inject(ob_label(
        as.character(p), text_width = Inf, halign = halign[i], fill = NA,
        !!!utils::modifyList(list(label.padding = ggplot2::margin(3, 6, 3, 6)), s$dots)
      ))
    }
    out$parts <- c(out$parts, ob_rectangle(
      ob_point(b[1] + b[3] / 2, b[2] - b[4] / 2), width = b[3], height = b[4],
      # a line that is not drawn, so that connectors take its color
      color = s$color, linetype = "blank",
      fill = if (curved) NA else fill[i], label = p, id = part_id
    ))
  }
  out
}

# a box with only some of its corners rounded; b is c(left, top, width, height)
parts_outline <- function(b, round, r) {
  cx <- c(nw = b[1], ne = b[1] + b[3], se = b[1] + b[3], sw = b[1])
  cy <- c(nw = b[2], ne = b[2], se = b[2] - b[4], sw = b[2] - b[4])
  inx <- c(nw = 1, ne = -1, se = -1, sw = 1)
  iny <- c(nw = -1, ne = -1, se = 1, sw = 1)
  from <- c(nw = 180, ne = 90, se = 0, sw = -90)
  r <- min(r, b[3], b[4])
  xy <- lapply(names(cx), \(k) {
    if (!round[[k]]) return(cbind(cx[[k]], cy[[k]]))
    t <- (from[[k]] - seq(0, 90, by = 5)) * pi / 180
    cbind(cx[[k]] + inx[[k]] * r + r * cos(t), cy[[k]] + iny[[k]] * r + r * sin(t))
  })
  xy <- do.call(rbind, xy)
  ob_point(xy[, 1], xy[, 2])
}

# Figures ----

if (isTRUE(get0("parts_demo"))) {
  parts_figs <- list()

  # A class diagram: a heading, then lists of lines, sized by their lines
  animal <- parts_box(
    c(name = "**Animal**", fields = "name: chr<br>age: int", methods = "speak()"),
    vertex_radius = 0.2, fill = c("#DEEFEC", NA, NA),
    halign = c("center", "left", "left"), id = "animal"
  )
  dog <- parts_box(
    c(name = "**Dog**", fields = "breed: chr", methods = "speak()<br>fetch()"),
    vertex_radius = 0.2, fill = c("#FFF2E8", NA, NA),
    halign = c("center", "left", "left"), id = "dog"
  ) |>
    place(animal, "below", sep = 1.2)
  parts_figs$class <- ggdiagram(font_size = 14) + animal + dog +
    connect(dog, animal, resect = 2)

  # Tables, joined row to row
  table_box <- \(name, rows, ...) {
    parts_box(
      c(list(name = paste0("**", name, "**")), rows), width = 4, halign = "left",
      fill = c("#a41e35", rep(c("white", "gray95"), length.out = length(rows))),
      vertex_radius = 0.15, ...
    )
  }
  students <- table_box("students", list(
    sid = list("sid", "int"), cohort = list("cohort", "chr")
  ))
  # one part of the heading's label is changed after the box is made
  students["name"]@label@color <- "white"
  scores <- table_box("scores", list(
    score_id = list("score_id", "int"), student = list("sid", "int"),
    list("score", "dbl")
  )) |> place(students, "right", sep = 2)
  scores["name"]@label@color <- "white"
  parts_figs$tables <- ggdiagram(font_size = 14) + students + scores +
    connect(students["sid"], scores["student"], resect = 1)

  # Side by side, turned, resized, and one part connected
  strip <- parts_box(
    c(a = "In", b = "Hidden", c = "Out"), where = "right", height = 1,
    width = 5, vertex_radius = 0.5, fill = c("gray80", "white", "#DEEFEC")
  )
  note <- ob_circle(ob_point(0, -2.5), 0.6, label = "Note")
  parts_figs$strip <- ggdiagram(font_size = 14) + strip + note +
    connect(note, strip["b"], resect = 2) +
    rotate(nudge(strip, 6, 0), 30, origin = ob_point(6, 0)) +
    rescale(nudge(strip, 6, -2.5), 0.5, origin = ob_point(6, -2.5))

  # A flowchart step whose text wraps, with a heading
  step <- \(head, text, ...) {
    parts_box(c(head = head, text = text), width = 3.5, height = 2.2, size = c(1, 2.4),
      fill = c("gray85", NA), vertex_radius = 0.25, ...)
  }
  s1 <- step("**1. Screen**", "Two raters read each abstract and vote to keep it")
  s2 <- step("**2. Code**", "Each study is coded twice and compared") |>
    place(s1, "right", sep = 1.2)
  parts_figs$steps <- ggdiagram(font_size = 13) + s1 + s2 + connect(s1, s2, resect = 2)
}
