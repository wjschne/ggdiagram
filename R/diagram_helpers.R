# Shared by path diagrams and graphs ----
#
# Used by both `ob_path_diagram()` and `ob_graph()`. What only one of them uses
# is in its own files (`path_*.R` and `graph*.R`). Moving nodes, which works on
# both, is in `path_place.R`.

# Layers ----

#' Which feedback loop each variable is in
#'
#' Variables that can be reached from one another along the paths are in the
#' same loop.
#' @param vars names of variables
#' @param edges data frame with `from` and `to`
#' @returns a named integer vector. The variables of a loop share a number,
#'   and any other variable has one of its own.
#' @keywords internal
#' @noRd
edge_loops <- function(vars, edges) {
  k <- length(vars)
  reach <- diag(k) > 0
  reach[cbind(match(edges$from, vars), match(edges$to, vars))] <- TRUE
  for (i in seq_len(k)) {
    reach <- reach | outer(reach[, i], reach[i, ], `&`)
  }
  stats::setNames(max.col(reach & t(reach), ties.method = "first"), vars)
}

#' Layer of each variable: 1 for variables with no incoming edges,
#' otherwise one more than the highest layer among them (the longest path).
#' The variables of a feedback loop share a layer, one past whatever outside
#' the loop comes before any of them.
#' @param loops whether loops are allowed, or an error
#' @keywords internal
#' @noRd
node_ranks <- function(vars, edges, loops = TRUE, call = rlang::caller_env()) {
  loop <- edge_loops(vars, edges)
  own <- edges$from[edges$from == edges$to]
  if (length(own) > 0 || (!loops && anyDuplicated(loop) > 0)) {
    looped <- if (length(own) > 0) own[1] else vars[loop == loop[duplicated(loop)][1]]
    cli::cli_abort(
      if (length(own) > 0) {
        "{.val {looped}} cannot predict itself."
      } else {
        "Loadings cannot form a loop: {.val {looped}} load on one another."
      },
      call = call
    )
  }
  # a layer for each loop, by its number
  rank <- integer(0)
  visit <- function(l) {
    key <- as.character(l)
    if (is.na(rank[key])) {
      from <- setdiff(loop[edges$from[loop[edges$to] == l]], l)
      rank[key] <<- if (length(from) == 0) 1L else 1L + max(vapply(from, visit, integer(1)))
    }
    rank[[key]]
  }
  stats::setNames(vapply(loop, visit, integer(1)), vars)
}

# Nodes and parts ----

#' The objects of a part of a path diagram, as a list
#' @keywords internal
#' @noRd
part_objects <- function(o) {
  if (is.null(o)) {
    list()
  } else if (S7::S7_inherits(o, ob_shape_list)) {
    S7::S7_data(o)
  } else {
    unbind(o)
  }
}

#' The objects of a part with the given ids, as a list (taking only those
#' apart from the rest, which is slow)
#' @keywords internal
#' @noRd
named_objects <- function(o, ids) {
  if (S7::S7_inherits(o, has_style)) {
    return(lapply(which(o@id %in% ids), \(i) o[i]))
  }
  Filter(\(p) p@id %in% ids, part_objects(o))
}

#' Bind a list of objects, or NULL if there are none
#' @keywords internal
#' @noRd
bind_or_null <- function(x) {
  if (length(x) == 0) {
    return(NULL)
  }
  shape_list_simplify(x)
}

#' A point on a node at an anchor: a named point of the node (e.g.,
#' `"north"` or `"northeast"` of a rectangle), or the point at an angle
#' (a name such as `"left"`, a number of degrees, or an `ob_angle`)
#' @keywords internal
#' @noRd
node_anchor <- function(node, a, arg, call) {
  if (is.character(a) && length(a) == 1 && S7::prop_exists(node, a)) {
    p <- S7::prop(node, a)
    if (S7::S7_inherits(p, ob_point)) {
      return(p)
    }
  }
  angle <- tryCatch(
    if (S7::S7_inherits(a, ob_angle)) a else degree(a),
    error = function(e) NULL
  )
  if (is.null(angle) || length(angle) != 1) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be an anchor of the node, such as {.val north}, or an angle, not {.val {a}}.",
        i = "Or give a point (e.g., {.code dg@observed[\"x1\"]@north}), which does not follow the node when it moves."
      ),
      call = call
    )
  }
  node@point_at(angle)
}

# Labels ----

# the least size of text (an em), in diagram units
diagram_label_em <- 0.45

#' Estimated width and height of label text, in diagram units, for text
#' whose size (an em) is `em` units
#'
#' Widths of characters are those of Helvetica (Arial), in ems; tags are
#' dropped. Height is one line. Both include half the padding of the
#' label.
#' @keywords internal
#' @noRd
label_size_estimate <- function(x, em = diagram_label_em) {
  x <- gsub("<[^>]+>", "", x)
  w <- vapply(strsplit(x, ""), \(ch) {
    sum(vapply(ch, \(c) {
      if (grepl("[0-9]", c)) {
        0.556
      } else if (c %in% c(".", ",", ":", ";", " ", "i", "l", "j", "'", "|")) {
        0.278
      } else if (c %in% c("-", "(", ")", "[", "]", "f", "t", "r")) {
        0.333
      } else if (c == "*") {
        0.389
      } else if (c %in% c("\u2212", "+", "=", "<", ">")) {
        0.584
      } else if (grepl("[A-Z]", c)) {
        0.667
      } else if (c %in% c("m", "w", "M", "W")) {
        0.833
      } else {
        0.556
      }
    }, numeric(1)))
  }, numeric(1))
  data.frame(
    # with half the label's padding (a quarter line on each side): the
    # boxes of neighboring labels may touch, but not their text
    width = ifelse(nzchar(x), (unname(w) + 0.25) * em, 0),
    height = ifelse(nzchar(x), 1.45 * em, 0)
  )
}

#' A path label, or none. With `outward` (degrees), the label is justified
#' to sit beyond its anchor in that direction (used for variances, so the
#' label does not cover the loop).
#' @keywords internal
#' @noRd
edge_label <- function(lb, outward = NULL) {
  if (length(lb) == 0 || !nzchar(lb)) {
    return(character(0))
  }
  if (is.null(outward)) {
    ob_label(lb, angle = 0)
  } else {
    ob_label(lb, angle = 0, polar_just = ob_polar(degree(outward), r = 1.2))
  }
}

#' Points at positions from 0 to 1 along a line, by its length
#' @keywords internal
#' @noRd
along_line <- function(p, position) {
  d <- c(0, cumsum(sqrt(rowSums(diff(p)^2))))
  at <- \(v) stats::approx(d, v, position * d[length(d)], ties = "ordered")$y
  cbind(at(p[, 1]), at(p[, 2]))
}

#' Slide labels along their lines, clear of what they cover
#'
#' A label stays in the middle unless it covers another line, another label, a
#' node, or the end of its own line there. Then it goes to the nearest place
#' that covers the least. Each label is placed three times, so that it takes
#' account of where the others went.
#' @param lines a list with a two-column matrix of points along each line
#'   between its nodes, or `NULL` where it is not known
#' @param size a matrix with the width and height of each line's label (0 for
#'   none)
#' @param boxes data frame of nodes: `box_x`, `box_y`, `width`, and `height`
#' @param position where along its line each label is, from 0 to 1
#' @param movable numbers of the lines whose labels may slide
#' @param center a matrix with the center of each label
#' @param head how long the arrowheads are, so that no part of one is covered;
#'   if 0, only its tip counts
#' @param two_headed numbers of the lines with an arrowhead at each end
#' @param gap how far the labels of other lines are kept from those
#' @returns `position`, with new values for the movable labels
#' @keywords internal
#' @noRd
slide_labels <- function(lines, size, boxes, position, movable, center, head = 0, two_headed = integer(0), gap = 0) {
  known <- !vapply(lines, is.null, logical(1))
  shown <- known & size[, 1] > 0 & !is.na(center[, 1])
  # steps of 0.05, nearest the middle first
  step <- seq(0.05, 0.35, by = 0.05)
  tried <- c(0.5, 0.5 + rbind(-step, step))
  # points close enough together that a label cannot fall between them
  points <- lapply(lines, \(p) {
    if (is.null(p)) p else along_line(p, seq(0, 1, length.out = 200))
  })
  spots <- lapply(lines, \(p) if (is.null(p)) p else along_line(p, tried))
  heads <- lapply(lines, \(p) {
    if (is.null(p) || head == 0) {
      return(p[nrow(p), , drop = FALSE])
    }
    long <- sum(sqrt(rowSums(diff(p)^2)))
    along_line(p, seq(max(0, 1 - head / long), 1, length.out = 6))
  })
  tails <- lapply(lines, \(p) {
    if (is.null(p) || head == 0) {
      return(p[1, , drop = FALSE])
    }
    long <- sum(sqrt(rowSums(diff(p)^2)))
    along_line(p, seq(0, min(1, head / long), length.out = 6))
  })
  covers <- function(e) {
    half <- size[e, ] / 2
    at <- spots[[e]]
    # 1 where a line runs through the middle of the label, falling to 0 near
    # its edge, because sizes are estimates
    on_line <- \(p, gap = 0) {
      off <- pmax(
        abs(outer(at[, 1], p[, 1], `-`)) / (half[1] + gap),
        abs(outer(at[, 2], p[, 2], `-`)) / (half[2] + gap)
      )
      pmin(pmax((0.9 - apply(off, 1, min)) / 0.4, 0), 1)
    }
    # how much of the label is on each box, as a share of the smaller one's
    # width and height
    on_box <- \(x, y, w, h) {
      dx <- half[1] + w / 2 - abs(outer(at[, 1], x, `-`))
      dy <- half[2] + h / 2 - abs(outer(at[, 2], y, `-`))
      most <- rep(1, length(tried))
      dx <- pmin(pmax(dx, 0) / outer(most, pmin(w, size[e, 1])), 1)
      dy <- pmin(pmax(dy, 0) / outer(most, pmin(h, size[e, 2])), 1)
      rowSums(matrix(dx * dy, nrow = length(tried)))
    }
    others <- setdiff(which(known), e)
    fixed_cost <- rowSums(cbind(
      0,
      vapply(others, \(k) {
        on_line(points[[k]], gap = if (k %in% two_headed && !(e %in% two_headed)) gap else 0)
      }, numeric(length(tried)))
    )) +
      6 * on_box(boxes$box_x, boxes$box_y, boxes$width, boxes$height) +
      # its own end, and above all its head
      on_line(lines[[e]][1, , drop = FALSE]) +
      3 * on_line(heads[[e]])
    if (e %in% two_headed) {
      fixed_cost <- fixed_cost + 3 * on_line(tails[[e]])
    }
    list(
      fixed = fixed_cost,
      on_labels = \(k) 3 * on_box(center[k, 1], center[k, 2], size[k, 1], size[k, 2])
    )
  }
  costs <- lapply(movable, covers)
  names(costs) <- movable
  for (pass in 1:3) {
    was <- position
    for (e in movable) {
      k <- setdiff(which(shown), e)
      # each step from the middle costs a little
      cost <- costs[[as.character(e)]]$fixed + abs(tried - 0.5)
      if (length(k) > 0) {
        cost <- cost + costs[[as.character(e)]]$on_labels(k)
      }
      best <- which.min(round(cost, 6))
      position[e] <- tried[best]
      center[e, ] <- spots[[e]][best, ]
    }
    if (identical(was, position)) {
      break
    }
  }
  position
}

# Styles set by hand with `@` ----
#
# A connector is made again from its recipe when a node moves, so a style set
# on it with `@` has to be kept in the recipe. Each recipe holds how its
# connector looked when it was last made (`look`). Whatever differs from that
# later was set by hand (`note_by_hand()`), and is set again on the new
# connector (`set_by_hand()`). A setting given to `restyle()` later wins
# (`drop_by_hand()`).

#' The style of a connector and of its label, and the text of the label
#' (`NA` for none)
#' @keywords internal
#' @noRd
connector_look <- function(o) {
  read <- \(o, nms) {
    nms <- setdiff(intersect(nms, S7::prop_names(o)), "id")
    stats::setNames(lapply(nms, \(nm) S7::prop(o, nm)), nms)
  }
  lb <- if (S7::prop_exists(o, "label")) o@label
  labeled <- S7::S7_inherits(lb, ob_label) && length(lb@label) == 1 &&
    !is.na(lb@label) && nzchar(lb@label)
  list(
    style = read(o, style_prop_names),
    label = if (labeled) read(lb, lb_styles),
    text = if (labeled) as.character(lb@label) else NA_character_
  )
}

#' Note in a recipe what was changed by hand since its connector was made
#' @param r a recipe
#' @param o its connector, as it is now
#' @param set_text a function of a recipe and text that sets the text of the
#'   label (`NA` for no label)
#' @returns the recipe, with the changes in `by_hand` (the text is set in the
#'   recipe itself)
#' @keywords internal
#' @noRd
note_by_hand <- function(r, o, set_text) {
  was <- r$look
  if (is.null(was)) {
    return(r)
  }
  now <- connector_look(o)
  # not set is empty in one object, and `NA` beside others that are set
  unset <- \(v) length(v) == 0 || (is.atomic(v) && all(is.na(v)))
  # an arrowhead is itself a list of one matrix, and is in a list of its own
  # once it has been bound
  bare <- \(v) {
    while (is.list(v) && length(v) == 1) {
      v <- v[[1]]
    }
    v
  }
  changes <- \(a, b) {
    b[!vapply(
      names(b),
      \(nm) {
        identical(bare(a[[nm]]), bare(b[[nm]])) || (unset(a[[nm]]) && unset(b[[nm]]))
      },
      logical(1)
    )]
  }
  for (part in c("style", "label")) {
    new <- changes(was[[part]], now[[part]])
    if (length(new) > 0) {
      r$by_hand[[part]][names(new)] <- new
    }
  }
  if (!identical(was$text, now$text)) {
    r <- set_text(r, now$text)
  }
  r$look <- now
  r
}

#' Set what was changed by hand on a connector that was made again
#' @keywords internal
#' @noRd
set_by_hand <- function(o, r, call = rlang::caller_env()) {
  style <- r$by_hand$style
  style <- style[intersect(names(style), S7::prop_names(o))]
  if (length(style) > 0) {
    S7::props(o) <- style
  }
  if (length(r$by_hand$label) > 0 && S7::S7_inherits(o@label, ob_label)) {
    o@label <- set_label_props(o@label, r$by_hand$label, call)
  }
  o
}

#' Forget changes made by hand that new settings replace
#' @param settings a named list, as given to `restyle()`
#' @param part `"style"` for a connector, `"label"` for its label
#' @keywords internal
#' @noRd
drop_by_hand <- function(r, settings, part = "style") {
  nms <- names(settings)
  if (S7::S7_inherits(settings$style, ob_style)) {
    nms <- c(nms, names(get_non_empty_props(settings$style)))
  }
  if (length(r$by_hand[[part]]) > 0) {
    r$by_hand[[part]] <- r$by_hand[[part]][setdiff(names(r$by_hand[[part]]), nms)]
  }
  if (part == "style" && S7::S7_inherits(settings$label, ob_label)) {
    # a new label
    r$by_hand$label <- NULL
  }
  r
}

# Text of labels ----

#' Is a `label` given to restyle() text, or a function that makes it (and
#' not a label object, or nothing)?
#' @keywords internal
#' @noRd
is_label_text <- function(v) {
  is.function(v) || rlang::is_formula(v) || (is.atomic(v) && length(v) > 0)
}

#' The new text of labels
#' @param current the text of the labels
#' @param text text (length 1, or one for each label), or a function (or
#'   formula) given the text of all the labels that are shown. `NA` keeps a
#'   label's text.
#' @returns text, one for each of `current`
#' @keywords internal
#' @noRd
new_label_text <- function(current, text, call = rlang::caller_env()) {
  n <- length(current)
  if (is.function(text) || rlang::is_formula(text)) {
    return(path_label_function(text, call = call, arg = "label")(current))
  }
  if (is.atomic(text) && !is.null(text)) {
    text <- as.character(text)
  }
  if (!is.character(text) || !(length(text) %in% c(1, n))) {
    cli::cli_abort(
      c(
        "{.arg label} must be text (length 1, or one for each of the {n} labels chosen) or a function.",
        i = "It is {.obj_type_friendly {text}} of length {length(text)}."
      ),
      call = call
    )
  }
  new <- rep_len(text, n)
  new[is.na(new)] <- current[is.na(new)]
  new
}

# Settings from restyle() ----

# Settings whose value for one object is itself a vector or list (e.g., a
# gradient is two or more colors), so that only a list gives one value for
# each of several parts
list_settings <- c(
  "gradient", "shade", "pattern", "shadow", "mark", "label.margin", "label.padding"
)

#' Which settings of restyle() give each of `n` chosen parts its own value
#'
#' A setting does when it has one value for each part: a vector or a list
#' of length `n` (not a matrix, data frame, or other object). For settings
#' whose value for one part is already a vector (`list_settings`, such
#' as `gradient`), only a list does, so that `gradient = c("red", "blue")`
#' is one gradient for all.
#' @returns a logical vector, one for each setting
#' @keywords internal
#' @noRd
each_has_own <- function(settings, n) {
  vapply(
    names(settings),
    \(nm) {
      v <- settings[[nm]]
      if (n <= 1 || length(v) != n || !is.null(dim(v)) || is.object(v)) {
        return(FALSE)
      }
      if (nm %in% list_settings) is.list(v) else is.atomic(v) || is.list(v)
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

# chooses the label of one part, after its id (e.g., "F =~ a label")
one_label_mark <- " label"

#' Set properties of a label, as `@` would, taking a plain `NA` as the type
#' of the property
#' @keywords internal
#' @noRd
set_label_props <- function(lbl, settings, call = rlang::caller_env()) {
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (is.logical(v) && length(v) > 0 && all(is.na(v))) {
      old <- S7::prop(lbl, nm)
      if (is.character(old) || is.numeric(old)) {
        v <- methods::as(v, class(old)[1])
      }
    }
    lbl <- tryCatch(
      {
        S7::prop(lbl, nm) <- v
        lbl
      },
      error = function(e) {
        cli::cli_abort(
          "{.arg {nm}} could not be set on the labels.",
          parent = e,
          call = call
        )
      }
    )
  }
  lbl
}
