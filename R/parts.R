# Boxes divided into parts ----
#
# `ob_parts()` makes ordinary rectangles, side by side, and puts them in an
# `ob_group()`, so there is no class for them. Each part has its own fill and
# line, and the corners of the box that it touches are rounded.

#' A box divided into parts
#'
#' @description
#' A rectangle divided into rows or columns, each with its own text, as in
#' class diagrams, database tables, and flowchart steps with a heading.
#'
#' @details
#' # Parts
#'
#' The parts are ordinary rectangles ([`ob_rectangle`]) in an [`ob_group`].
#' The box is moved, turned, resized, placed, and connected as one, and each
#' part can be read, changed, and connected on its own by its name (e.g.,
#' `box["name"]@fill <- "gold"` and `connect(box["name"], other)`).
#'
#' An element of `label` that is a list divides its part the other way: rows
#' into columns, or columns into rows. A divided part is a group in the
#' group, so a whole row of a table can be connected, too.
#'
#' # Sizes
#'
#' Without a `height`, the box is as tall as its text: `line_height` for each
#' line, and `line_pad` for each part. Only lines broken with `<br>` or
#' `"\n"` are counted, because the size of text is not known until it is
#' drawn. Text wraps to the width of its part, so give a `height` (or
#' `ratio`) when it takes more lines. Text that does not fit gives a warning
#' when the plot is drawn.
#'
#' @param label the text of the parts, in order: a character vector or a
#'   list. Its names are the `id`s of the parts. An element of a list can be
#'   an [ob_label()], for a style of its own, or another list, which divides
#'   the part the other way.
#' @param center [`ob_point`] at the center of the box
#' @param width,height size of the box. Without a `height`, it is set by the
#'   lines of text.
#' @param where direction from each part to the next: `"south"` (or
#'   `"below"`), `"east"` (`"right"`), `"north"`, `"west"`, or their angles
#' @param ratio the sizes of the parts relative to each other (e.g.,
#'   `c(1, 3)`). By default, rows are sized by their lines of text, and
#'   columns are equal.
#' @param line_height height of a line of text, in plot units
#' @param line_pad height added to each part, in plot units
#' @param vertex_radius radius of the corners of the box, in plot units: one
#'   number, or named corners or sides, as in [ob_rectangle()]
#' @param color,fill,linewidth,linetype,alpha style of the parts, one value
#'   for all or one for each part
#' @param shadow a shadow under the whole box (see [shadow_drop()])
#' @param halign alignment of the text: `"left"`, `"center"`, `"right"`, or a
#'   number from 0 to 1. One value for all parts or one for each.
#' @param style an [`ob_style`] for the parts and their text
#' @param x,y x and y coordinates of the center, which override `center`
#' @param id character string to identify the box
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> other style properties of
#'   the parts (e.g., `shade`) or their text (e.g., `text.color`, `size`,
#'   `fontface`), one value for all parts or one for each. `NA` leaves a
#'   property of the text unset.
#' @returns An [`ob_group`] whose members are the parts
#' @seealso [ob_group()] for what can be done with the box
#' @export
#' @examples
#' animal <- ob_parts(
#'   c(name = "**Animal**", fields = "name<br>age", methods = "speak()"),
#'   fill = c("#DEEFEC", NA, NA),
#'   halign = c("center", "left", "left"),
#'   vertex_radius = 0.2
#' )
#'
#' # Rows divided into columns, and connected by name
#' visits <- ob_parts(
#'   list(
#'     title = "**visits**",
#'     visit = list("visit_id", "int"),
#'     animal = list("animal", "chr")
#'   ),
#'   x = 6,
#'   width = 4,
#'   fill = c("#A41E35", NA, NA),
#'   text.color = c("white", NA, NA)
#' )
#'
#' ggdiagram(font_size = 14) +
#'   animal +
#'   visits +
#'   connect(visits["animal"], animal["name"], resect = 2)
ob_parts <- function(
  label,
  center = ob_point(0, 0),
  width = 3,
  height = numeric(0),
  where = "south",
  ratio = numeric(0),
  line_height = 0.4,
  line_pad = 0.3,
  vertex_radius = 0,
  alpha = numeric(0),
  color = character(0),
  fill = character(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  shadow = list(),
  halign = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
) {
  call <- rlang::current_env()
  label <- parts_labels(label, call = call)
  where <- parts_direction(where, call = call)
  parts_check_number(width, "width", call = call)
  parts_check_number(line_height, "line_height", call = call)
  parts_check_number(line_pad, "line_pad", zero = TRUE, call = call)
  if (length(height) == 0) {
    height <- parts_height(label, where, line_height, line_pad)
  }
  parts_check_number(height, "height", call = call)
  if (!S7::S7_inherits(center, ob_point) || center@length != 1) {
    cli::cli_abort("{.arg center} must be one {.cls ob_point}, not {.obj_type_friendly {center}}.")
  }
  if (length(x) > 1 || length(y) > 1) {
    cli::cli_abort("{.fn ob_parts} makes one box, so {.arg x} and {.arg y} must each be one number.")
  }
  x <- if (length(x) == 1) x else center@x
  y <- if (length(y) == 1) y else center@y

  if (!is.numeric(vertex_radius) || inherits(vertex_radius, "unit")) {
    cli::cli_abort(
      "{.arg vertex_radius} must be a number in plot units, not {.obj_type_friendly {vertex_radius}}."
    )
  }
  if (is.null(names(vertex_radius))) {
    parts_check_number(vertex_radius, "vertex_radius", zero = TRUE, call = call)
    vertex_radius <- c(north = vertex_radius, south = vertex_radius)
  }

  s <- if (S7::S7_inherits(style, ob_style)) style else ob_style()
  s <- s +
    ob_style(
      alpha = alpha,
      color = color,
      fill = fill,
      linewidth = linewidth,
      linetype = linetype,
      shadow = shadow,
      halign = halign
    ) +
    ob_style(...)
  s <- group_style_list(s)
  card <- NULL
  if (length(s$shadow) > 0) {
    # one shadow, under all of the parts
    card <- ob_rectangle(
      ob_point(x, y),
      width = width,
      height = height,
      vertex_radius = vertex_radius,
      color = NA,
      fill = paper_color(),
      shadow = s$shadow
    )
    s$shadow <- NULL
  }

  parts <- parts_divide(
    label,
    box = c(x = x, y = y, width = width, height = height),
    where = where,
    ratio = ratio,
    radii = rectangle_radii(vertex_radius),
    style = s,
    line_height = line_height,
    line_pad = line_pad,
    call = call
  )
  ob_group(card, parts, id = id)
}

#' The text of the parts as a list, checked
#' @keywords internal
#' @noRd
parts_labels <- function(label, call) {
  if (S7::S7_inherits(label, ob_label)) {
    label <- unbind(label)
  }
  if (length(label) == 0) {
    cli::cli_abort("{.arg label} must have text for at least one part.", call = call)
  }
  out <- lapply(as.list(label), \(p) {
    if (rlang::is_bare_list(p)) {
      return(parts_labels(p, call = call))
    }
    if (S7::S7_inherits(p, ob_label)) {
      if (p@length != 1) {
        cli::cli_abort("Each part takes one {.fn ob_label}, not {p@length}.", call = call)
      }
      return(p)
    }
    p <- if (is.null(p)) "" else as.character(p)
    if (length(p) != 1) {
      cli::cli_abort(
        c(
          "Each part takes one string, not {length(p)}.",
          i = "To divide a part, give a list (e.g., {.code list(\"a\", \"b\")})."
        ),
        call = call
      )
    }
    if (is.na(p)) "" else p
  })
  names(out) <- rlang::names2(label)
  out
}

parts_check_number <- function(x, arg, zero = FALSE, call) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 0 || (x == 0 && !zero)) {
    what <- if (zero) "number, 0 or more" else "positive number"
    cli::cli_abort("{.arg {arg}} must be one {what}.", call = call)
  }
}

#' The direction of the parts, as the side that the last one is on
#' @keywords internal
#' @noRd
parts_direction <- function(where, call) {
  th <- if (length(where) == 1) degree(where)@degree %% 360 else NA
  side <- c("east", "north", "west", "south")[match(round(th, 6), c(0, 90, 180, 270))]
  if (is.na(side)) {
    cli::cli_abort(
      "{.arg where} must be one of the four sides (e.g., {.val south} or {.val east}).",
      call = call
    )
  }
  side
}

parts_stacked <- function(where) where %in% c("north", "south")

# columns run left to right and rows run down in a part divided the other way
parts_across <- function(where) if (parts_stacked(where)) "east" else "south"

#' Heights of the parts by their lines of text, and of the whole
#' @keywords internal
#' @noRd
parts_heights <- function(label, where, line_height, line_pad) {
  vapply(label, \(p) {
    if (rlang::is_bare_list(p)) {
      return(parts_height(p, parts_across(where), line_height, line_pad))
    }
    text <- if (S7::S7_inherits(p, ob_label)) as.character(p@label) else p
    breaks <- lengths(regmatches(text, gregexpr("<br */?>|\n", text)))
    (breaks + 1) * line_height + line_pad
  }, numeric(1))
}

parts_height <- function(label, where, line_height, line_pad) {
  h <- parts_heights(label, where, line_height, line_pad)
  if (parts_stacked(where)) sum(h) else max(h)
}

#' The value of each style for one part
#' @param style a list of styles
#' @param i,k the part and the number of parts
#' @keywords internal
#' @noRd
parts_style <- function(style, i, k, call) {
  for (nm in names(style)) {
    n <- length(style[[nm]])
    if (n != 1 && n != k) {
      cli::cli_abort(
        "{.arg {nm}} must have one value or one for each of the {k} part{?s}, not {n}.",
        call = call
      )
    }
    if (n > 1) {
      style[[nm]] <- style[[nm]][i]
    }
  }
  style
}

#' The parts of a box, or of a part, as rectangles and groups
#' @param box `c(x, y, width, height)`, with the center
#' @param radii the radius of each corner of the box
#' @returns a list of rectangles, and a group for each divided part
#' @keywords internal
#' @noRd
parts_divide <- function(
  label,
  box,
  where,
  ratio,
  radii,
  style,
  line_height,
  line_pad,
  call
) {
  k <- length(label)
  if (length(ratio) == 0) {
    ratio <- if (parts_stacked(where)) {
      parts_heights(label, where, line_height, line_pad)
    } else {
      rep(1, k)
    }
  } else if (!is.numeric(ratio) || length(ratio) != k || !all(is.finite(ratio) & ratio > 0)) {
    cli::cli_abort(
      "{.arg ratio} must have a positive number for each of the {k} part{?s}.",
      call = call
    )
  }
  share <- unname(ratio) / sum(ratio)
  # the middle of each part, as a share of the box from its center
  at <- cumsum(share) - share / 2 - 0.5
  if (where %in% c("south", "west")) {
    at <- -at
  }
  before <- c(east = "west", west = "east", north = "south", south = "north")[[where]]

  lapply(seq_len(k), \(i) {
    b <- box
    if (parts_stacked(where)) {
      b[["y"]] <- box[["y"]] + at[i] * box[["height"]]
      b[["height"]] <- share[i] * box[["height"]]
    } else {
      b[["x"]] <- box[["x"]] + at[i] * box[["width"]]
      b[["width"]] <- share[i] * box[["width"]]
    }
    r <- radii
    # corners that are inside the box are square
    if (i > 1) r[grepl(before, names(r), fixed = TRUE)] <- 0
    if (i < k) r[grepl(where, names(r), fixed = TRUE)] <- 0
    s <- parts_style(style, i, k, call = call)
    id <- if (nzchar(names(label)[i])) names(label)[i] else character(0)
    if (rlang::is_bare_list(label[[i]])) {
      return(ob_group(
        parts_divide(
          label[[i]], b, parts_across(where), numeric(0), r, s,
          line_height, line_pad, call = call
        ),
        id = id
      ))
    }
    shape_style <- s[names(s) %in% rc_styles]
    rlang::inject(ob_rectangle(
      ob_point(b[["x"]], b[["y"]]),
      width = b[["width"]],
      height = b[["height"]],
      vertex_radius = if (any(r > 0)) r else numeric(0),
      label = parts_label(label[[i]], s[setdiff(names(s), rc_styles)]),
      id = id,
      !!!shape_style
    ))
  })
}

#' The label of a part: text that wraps to the part, unless it says otherwise
#' @keywords internal
#' @noRd
parts_label <- function(label, style) {
  style <- style[!vapply(style, \(v) is.atomic(v) && !inherits(v, "unit") && all(is.na(v)), NA)]
  defaults <- list(
    text_width = Inf,
    halign = 0.5,
    fill = NA_character_,
    label.padding = class_margin(ggplot2::margin(3, 6, 3, 6))
  )
  style <- c(style, defaults[setdiff(names(defaults), names(style))])
  style <- style[names(style) %in% lb_styles]
  if (!S7::S7_inherits(label, ob_label)) {
    return(rlang::inject(ob_label(label, !!!style)))
  }
  made <- ob_label(label@label)
  for (nm in names(style)) {
    # a value that every label is made with (e.g., the white fill) counts as
    # not set
    if (length(S7::prop(label, nm)) == 0 || identical(S7::prop(label, nm), S7::prop(made, nm))) {
      S7::prop(label, nm) <- style[[nm]]
    }
  }
  label
}
