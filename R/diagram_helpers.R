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
