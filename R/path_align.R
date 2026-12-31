# align_labels ----

#' Line up the labels of paths in a path diagram
#'
#' @description
#' `align_labels()` slides the labels of chosen paths in a diagram made by
#' [ob_path_diagram()] along their paths, so that the labels of paths between
#' the same two layers line up: at the same height when the layers are
#' stacked (`direction = "up"` or `"down"`), or at the same `x` when they
#' run side by side (`"left"` or `"right"`). Each label stays on its own
#' path, whether the path is straight or curved.
#'
#' Where labels of paths from different nodes would overlap at the shared
#' coordinate, as where the loadings of the intercept and slope of a growth
#' model with many waves cross on their way to the same indicators, each node's
#' labels get a coordinate of their own, a label apart and centered on the shared one.
#' The node first in reading order (leftmost, or topmost) has its labels
#' nearest the nodes.
#'
#' The alignment is kept with the diagram: when [restyle()] or [place()]
#' redraws a path, its label is lined up again, so the order of these steps
#' does not matter. Aligning a path again replaces its earlier alignment.
#'
#' A path that does not reach the shared coordinate (e.g., one given a
#' `value` beyond its ends) keeps its label where it was, with a warning.
#' When the alignment is applied again (by [restyle()], [place()], and
#' others, often while a layout is half rearranged), such a label goes
#' quietly to `position` along its path instead.
#' @param x a diagram made by [ob_path_diagram()]
#' @param id which paths, chosen as in [restyle()]: their `id`s, in lavaan
#'   syntax (e.g., `"visual =~ x1"`, `"x4 ~ x1"`), as a character vector;
#'   one or more of the keywords `"paths"` (all loadings, regressions, and
#'   paths from error nodes), `"loadings"`, `"weights"`, `"regressions"`, and
#'   `"error paths"`; or a <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of
#'   the `id`s, such as `starts_with("visual =~")`. Only paths can be
#'   chosen.
#' @param position where along the paths the labels go, from 0 (the start
#'   of each path) to 1 (its end). The labels of paths between the same two
#'   layers line up where this position falls on them, on average. For weights
#'   beside loadings, whose arrows run the other way, it counts from the
#'   composite. `NULL`
#'   (with no `value`) removes the alignment of the chosen paths, putting
#'   their labels back where [ob_path_diagram()] had them (e.g., before placing a
#'   label by hand, which a later [restyle()] or [place()] would otherwise
#'   align again).
#' @param value a coordinate (`y`, or `x` when the layers run side by
#'   side) for every chosen label, used instead of `position`
#' @returns the diagram, with the labels of the chosen paths lined up
#' @seealso [ob_path_diagram()], [restyle()], [place_path_diagram]
#' @export
#' @examples
#' model <- "
#' visual  =~ .8*x1 + .4*x2 + .6*x3
#' textual =~ .9*x4 + .8*x5
#' "
#'
#' # the labels of loadings are at one height already; move those of visual
#' # nearer the indicators
#' dg <- ob_path_diagram(model, residuals = "none") |>
#'   align_labels(starts_with("visual =~"), position = 0.7)
#' ggdiagram(font_size = 14) + dg
align_labels <- function(x, id = "paths", position = 0.5, value = NULL) {
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}."
    )
  }
  # position = NULL (with no value) removes the alignment
  remove <- is.null(position) && is.null(value)
  if (!is.null(position) && (!is.numeric(position) || length(position) != 1 ||
    is.na(position) || position < 0 || position > 1)) {
    cli::cli_abort(
      "{.arg position} must be a number from 0 to 1, or {.code NULL}, not {.obj_type_friendly {position}}."
    )
  }
  if (!is.null(value) &&
    (!is.numeric(value) || length(value) != 1 || !is.finite(value))) {
    cli::cli_abort(
      "{.arg value} must be a single number, not {.obj_type_friendly {value}}."
    )
  }
  # the default ("paths") is used explicitly, because capturing a missing
  # argument does not give its default
  id_quo <- if (missing(id)) rlang::quo("paths") else rlang::enquo(id)
  call <- rlang::current_env()
  path_in_groups(x, call = call, f = \(x) {
    path_align_chosen(x, path_select(x, id_quo, call = call), position, value, remove, call)
  })
}

path_align_chosen <- function(x, chosen, position, value, remove, call) {
  if (length(chosen) == 0) {
    return(x)
  }
  roles <- vapply(x@recipes[chosen], \(r) r$role, character(1))
  # moderators' arrows end on paths, not in a layer, so keywords such as
  # "paths" leave them out
  if (any(roles != "moderation")) {
    chosen <- chosen[roles != "moderation"]
    roles <- roles[roles != "moderation"]
  }
  not_path <- chosen[!(roles %in% c("loading", "regression", "error"))]
  if (length(not_path) > 0) {
    cli::cli_abort(
      c(
        "{.arg id} must choose paths, not {.val {not_path}}.",
        i = "Labels of variances, covariances, and moderators' arrows cannot be aligned."
      ),
      call = call
    )
  }
  # a path aligned again keeps only its latest alignment
  kept <- lapply(x@alignments, \(a) {
    a$ids <- setdiff(a$ids, chosen)
    a
  })
  kept <- Filter(\(a) length(a$ids) > 0, kept)
  if (remove) {
    # redraw the paths, which puts their labels back where ob_path_diagram()
    # puts them, and keep the other alignments
    x@alignments <- kept
    return(path_rebuild(x, chosen, call = call))
  }
  x@alignments <- c(
    kept,
    list(list(ids = chosen, position = position %||% 0.5, value = value))
  )
  path_slide_labels(path_realign(x, warn_last = TRUE, call = call))
}

#' Apply the diagram's label alignments, in the order they were given
#'
#' Alignments are applied again whenever paths are redrawn (by [place()],
#' [restyle()], and others), often while a layout is half changed. Those
#' applications are quiet: a label that its path does not reach goes to the
#' alignment's position along its own path. Only the alignment just given
#' to [align_labels()] (`warn_last = TRUE`) warns about such labels.
#' @keywords internal
#' @noRd
path_realign <- function(x, warn_last = FALSE, call = rlang::caller_env()) {
  n <- length(x@alignments)
  for (i in seq_len(n)) {
    x <- path_align(
      x,
      x@alignments[[i]],
      warn = warn_last && i == n,
      call = call
    )
  }
  x
}

#' Line up the labels of the paths in one alignment: paths between the same
#' two layers share a coordinate along the direction of the layers
#'
#' A path that does not reach its target keeps its label where it was, with
#' a warning (`warn = TRUE`), or quietly has it at `a$position` along it.
#' @keywords internal
#' @noRd
path_align <- function(x, a, warn = FALSE, call) {
  objects <- part_objects(x@paths)
  if (length(objects) == 0) {
    return(x)
  }
  ids <- vapply(objects, \(o) o@id, character(1))
  # (the levels of a two-level model each have a direction)
  view <- path_level_view(x, unlist(lapply(x@recipes[intersect(a$ids, ids)], \(r) r$vars)))
  axis <- if (view@direction %in% c("up", "down")) "y" else "x"
  lay <- x@layout
  k <- match(intersect(a$ids, ids), ids)
  k <- k[vapply(
    objects[k],
    \(o) S7::S7_inherits(o@label, ob_label),
    logical(1)
  )]
  if (length(k) == 0) {
    return(x)
  }
  # paths between nodes at the same two levels (the same two layers, unless
  # a node was moved) form a group
  level <- function(v) {
    S7::prop(path_node(x, v)@center, axis)
  }
  ends <- lapply(k, \(i) {
    r <- x@recipes[[ids[i]]]
    from <- if (r$role == "error") paste0("e_", r$vars) else r$vars[1]
    to <- if (r$role == "error") r$vars else r$vars[2]
    round(c(level(from), level(to)), 6)
  })
  group <- vapply(ends, \(e) paste(sort(e), collapse = " "), character(1))
  # paths across the axis (between nodes at one level) have no coordinate
  # to share along it
  across <- vapply(ends, \(e) e[1] == e[2], logical(1))
  k <- k[!across]
  group <- group[!across]
  missed <- character(0)
  for (g in unique(group)) {
    kg <- k[group == g]
    target <- a$value
    # the arrows of weights run the other way from those of loadings, so that
    # among loadings (and when ob_path_diagram() aligns them) their positions
    # count from the composite
    is_weight <- vapply(x@recipes[ids[kg]], path_is_weight, logical(1))
    counted_back <- is_weight & (isTRUE(a$from_construct) | !all(is_weight))
    position <- ifelse(counted_back, 1 - a$position, a$position)
    if (is.null(target)) {
      target <- mean(purrr::map2_dbl(
        objects[kg],
        position,
        \(o, p) S7::prop(o@midpoint(p), axis)
      ))
    }
    targets <- path_stack_targets(x, objects[kg], ids[kg], axis, target)
    # the line of a growth model's loadings, a share of the way from the
    # centers of the waves to those of the factors, if they fit there
    if (!is.null(a$share)) {
      e <- unlist(ends[!across][which(k == kg[1])])
      line <- path_stack_targets(x, objects[kg], ids[kg], axis, e[2] + a$share * (e[1] - e[2]))
      if (length(unique(line)) == 1) {
        targets <- line
      }
    }
    for (j in seq_along(kg)) {
      i <- kg[j]
      o <- objects[[i]]
      p <- path_point_at(o, axis, targets[j])
      if (is.null(p)) {
        if (warn) {
          missed <- c(missed, ids[i])
          next
        }
        p <- o@midpoint(position[[j]])
      }
      if (!S7::S7_inherits(o, ob_segment)) {
        o@label_sloped <- FALSE
      }
      # (not `NA`, with which it would leave the line when it is drawn)
      o@label@position <- 0.5
      o@label@center <- p
      objects[[i]] <- o
    }
  }
  if (length(missed) > 0) {
    cli::cli_warn(
      c(
        "{cli::qty(length(missed))}{?This path does/These paths do} not reach {.code {axis} = {round(target, 3)}}, so {cli::qty(length(missed))}{?its label stays/their labels stay} where {?it was/they were}: {.val {missed}}.",
        i = "Give {.fn align_labels} a {.arg value} the paths reach, or a {.arg position}."
      ),
      call = call
    )
  }
  x@paths <- bind_or_null(objects)
  x
}

#' Where along the axis each label of a group of aligned paths goes. All at
#' `target`, unless labels of paths from different nodes would overlap
#' there, as where the loadings of two factors cross on their way to the
#' same indicators (e.g., in growth models). Then the labels of each source
#' node get a height of their own, a label's height (and a margin) apart and
#' centered on `target`; the source first in reading order (leftmost, or
#' topmost) is nearest the sources.
#' @keywords internal
#' @noRd
path_stack_targets <- function(x, objects, ids, axis, target) {
  n <- length(objects)
  targets <- rep(target, n)
  across <- if (axis == "y") "x" else "y"
  from <- vapply(ids, \(id) {
    r <- x@recipes[[id]]
    if (r$role == "error") paste0("e_", r$vars) else r$vars[1]
  }, character(1))
  if (length(unique(from)) < 2) {
    return(targets)
  }
  em <- max(diagram_label_em, path_layout_side(x@layout) * path_label_share)
  size <- label_size_estimate(
    vapply(objects, \(o) paste(o@label@label, collapse = ""), character(1)),
    em = em
  )
  pts <- lapply(objects, path_point_at, axis = axis, value = target)
  at <- vapply(pts, \(p) {
    if (is.null(p)) NA_real_ else S7::prop(p, across)
  }, numeric(1))
  # the box of a label is its width across the axis and its height along it
  # when the layers are stacked, and the other way when they run side by
  # side
  half_across <- if (axis == "y") size$width / 2 else size$height / 2
  half_along <- if (axis == "y") size$height / 2 else size$width / 2
  crowded <- FALSE
  for (i in seq_len(n - 1)) {
    for (j in (i + 1):n) {
      if (from[i] != from[j] && !is.na(at[i]) && !is.na(at[j]) &&
        size$width[i] > 0 && size$width[j] > 0 &&
        abs(at[i] - at[j]) < half_across[i] + half_across[j]) {
        crowded <- TRUE
      }
    }
  }
  if (!crowded) {
    return(targets)
  }
  sources <- unique(from)
  source_at <- vapply(
    sources,
    \(v) S7::prop(path_node(x, v)@center, across),
    numeric(1)
  )
  # reading order: left to right, or top to bottom
  sources <- sources[order(if (axis == "y") source_at else -source_at)]
  source_level <- S7::prop(path_node(x, sources[1])@center, axis)
  toward <- sign(source_level - target)
  if (toward == 0) {
    toward <- 1
  }
  step <- 2 * max(half_along) + path_label_margin
  m <- length(sources)
  offset <- ((m + 1) / 2 - seq_len(m)) * step * toward
  target + offset[match(from, sources)]
}

#' The point on one path where its `axis` coordinate is `value`, or NULL if
#' the path does not reach it. Of several such points on a curve, the one
#' nearest the label.
#' @keywords internal
#' @noRd
path_point_at <- function(o, axis, value) {
  eps <- 1e-8
  if (S7::S7_inherits(o, ob_segment)) {
    a <- S7::prop(o@p1, axis)
    b <- S7::prop(o@p2, axis)
    if (abs(b - a) < eps || value < min(a, b) - eps || value > max(a, b) + eps) {
      return(NULL)
    }
    t <- (value - a) / (b - a)
    return(ob_point(
      o@p1@x + t * (o@p2@x - o@p1@x),
      o@p1@y + t * (o@p2@y - o@p1@y)
    ))
  }
  pts <- if (S7::S7_inherits(o, ob_bezier)) {
    if (axis == "y") o@point_at_y(value) else o@point_at_x(value)
  } else if (S7::S7_inherits(o, ob_arc)) {
    line <- if (axis == "y") {
      ob_line(intercept = value)
    } else {
      ob_line(xintercept = value)
    }
    intersection(o, line)
  } else {
    NULL
  }
  if (is.null(pts) || pts@length == 0) {
    return(NULL)
  }
  d <- (pts@x - o@label@center@x)^2 + (pts@y - o@label@center@y)^2
  pts[which.min(d)]
}

# Labels that slide clear of others ----

#' Slide the labels of regressions clear of other labels, paths, and nodes
#'
#' Whenever connectors are drawn again (`path_rebuild()`), lined up, or
#' omitted, the label of a regression that covers another path or label
#' (e.g., where cross-lagged paths meet) slides along its path, as in
#' `ob_graph()`. Labels that are aligned (`align_labels()`), were given a
#' position, or belong to paths that run beside each other (`path_beside()`)
#' stay where they are. Diagrams with moderators spread their labels
#' themselves (`path_spread_moderator_labels()`), because several arrows from
#' a moderator can share a start or a line.
#'
#' The connectors are not drawn again, so that they keep any changes made to
#' them. The positions are also kept in the arguments of the recipes, for when
#' they are.
#' @keywords internal
#' @noRd
path_slide_labels <- function(x) {
  recipes <- x@recipes
  own_way <- vapply(recipes, \(r) r$role == "moderation", logical(1))
  aligned <- unlist(lapply(x@alignments, \(a) a$ids))
  can_slide <- vapply(recipes, \(r) {
    (r$role == "regression" || path_cov_slides(x, r)) &&
      S7::S7_inherits(r$args$label, ob_label) &&
      !(r$args$id %in% aligned) &&
      is.null(r$label_settings$position)
  }, logical(1))
  if (any(own_way) || !any(can_slide)) {
    return(x)
  }
  em <- path_em(x@layout)
  lines <- c(
    path_label_lines(x@paths, em),
    path_label_lines(x@variances, em),
    path_label_lines(x@covariances, em)
  )
  ids <- vapply(lines, \(l) l$id, character(1))
  drawn_at <- vapply(lines, \(l) l$position, numeric(1))
  kept_at <- vapply(ids, \(id) {
    p <- if (isTRUE(can_slide[id])) recipes[[id]]$args$label@position
    if (length(p) != 1) NA_real_ else if (is.na(p)) 0.5 else p
  }, numeric(1))
  # (the maker of a path, or path_beside(), may have put its label elsewhere)
  movable <- which(!is.na(kept_at) & !is.na(drawn_at) & abs(kept_at - drawn_at) < 1e-9)
  if (length(movable) == 0) {
    return(x)
  }
  points <- lapply(lines, \(l) l$points)
  size <- do.call(rbind, lapply(lines, \(l) l$size))
  center <- do.call(rbind, lapply(lines, \(l) l$center))
  for (i in movable) {
    center[i, ] <- along_line(points[[i]], 0.5)
  }
  position <- slide_labels(
    points, size, path_boxes(x), rep(0.5, length(lines)), movable, center,
    head = em,
    two_headed = which(vapply(recipes[ids], \(r) r$role == "covariance", logical(1))),
    # beside a covariance, the label of a path could be taken for the
    # covariance's own
    gap = em
  )
  moved <- movable[abs(position[movable] - drawn_at[movable]) > 1e-9]
  if (length(moved) == 0) {
    return(x)
  }
  parts <- list(
    paths = part_objects(x@paths),
    covariances = part_objects(x@covariances)
  )
  for (i in moved) {
    part <- if (recipes[[ids[i]]]$role == "covariance") "covariances" else "paths"
    k <- match(ids[i], vapply(parts[[part]], \(o) o@id, character(1)))
    o <- parts[[part]][[k]]
    # (back at the middle, it is centered on what is seen of its path)
    kept <- if (position[i] == 0.5) NA_real_ else position[i]
    o@label@position <- kept
    if (S7::S7_inherits(o, ob_arc) && isTRUE(o@label_sloped)) {
      # (text along an arc is drawn at the share of it in `hjust`)
      o@label@hjust <- position[i]
      # (not a change by hand: note_by_hand())
      x@recipes[[ids[i]]]$look$label$hjust <- position[i]
    }
    p <- o@midpoint(position[i])
    o@label@center <- ob_point(p@x, p@y)
    parts[[part]][[k]] <- o
    x@recipes[[ids[i]]]$args$label@position <- kept
  }
  for (part in unique(ifelse(vapply(recipes[ids[moved]], \(r) r$role == "covariance", logical(1)), "covariances", "paths"))) {
    S7::prop(x, part) <- bind_or_null(parts[[part]])
  }
  x
}

#' Whether the label of a covariance slides along it, as those of regressions
#' do: one between variables in a middle layer, which paths can cross
#' @keywords internal
#' @noRd
path_cov_slides <- function(x, r) {
  x <- path_level_view(x, r$vars)
  r$role == "covariance" && !isTRUE(r$on_error) &&
    path_between_layers(x@layout, r$vars[1], r$vars[2]) &&
    (path_joins_errors(x, r) || !path_cov_ends(x, r)$beside)
}

#' The points along each connector in a part of a path diagram, and its label
#'
#' They are read from the table of connectors, because splitting it into
#' single connectors is slow.
#' @param part `x@paths`, `x@variances`, or `x@covariances`
#' @param em the size of text, in diagram units
#' @returns a list with one element for each connector: `id`, `points` (a
#'   two-column matrix), `position` of the label (`NA` if none), and the
#'   `size` and `center` of the label
#' @keywords internal
#' @noRd
path_label_lines <- function(part, em) {
  if (is.null(part)) {
    return(list())
  }
  tables <- if (S7::S7_inherits(part, ob_shape_list)) S7::S7_data(part) else list(part)
  at <- seq(0, 1, length.out = 50)
  unlist(recursive = FALSE, lapply(tables, \(o) {
    n <- o@length
    points <- if (S7::S7_inherits(o, ob_segment)) {
      ends <- lapply(list(o@p1@x, o@p1@y, o@p2@x, o@p2@y), rep_len, n)
      lapply(seq_len(n), \(i) {
        cbind(c(ends[[1]][i], ends[[3]][i]), c(ends[[2]][i], ends[[4]][i]))
      })
    } else if (S7::S7_inherits(o, ob_bezier)) {
      # (midpoint() finds points by length, which is slow)
      p <- if (S7::S7_inherits(o@p, ob_point)) list(o@p) else o@p
      lapply(p, \(cp) bezier::bezier(at, p = cbind(cp@x, cp@y)))
    } else {
      lapply(if (n == 1) list(o) else unbind(o), \(one) {
        p <- one@midpoint(at)
        cbind(p@x, p@y)
      })
    }
    out <- lapply(seq_len(n), \(i) {
      list(
        id = o@id[i],
        points = points[[i]],
        position = NA_real_,
        size = c(0, 0),
        center = c(NA_real_, NA_real_)
      )
    })
    lb <- o@label
    if (!S7::S7_inherits(lb, ob_label)) {
      return(out)
    }
    text <- rep_len(as.character(lb@label), n)
    text[is.na(text)] <- ""
    size <- as.matrix(label_size_estimate(text, em = em))
    # labels without a justification of their own are centered
    just <- lapply(list(lb@hjust, lb@vjust), \(j) {
      if (!is.numeric(j) || length(j) == 0) j <- 0.5
      j <- rep_len(j, n)
      ifelse(is.na(j), 0.5, j)
    })
    position <- rep_len(as.numeric(lb@position), n)
    position[is.na(position)] <- 0.5
    cx <- rep_len(lb@center@x, n)
    cy <- rep_len(lb@center@y, n)
    sloped <- S7::S7_inherits(o, ob_arc) & rep_len(o@label_sloped, n)
    for (i in which(nzchar(text))) {
      s <- unname(size[i, ])
      if (sloped[i]) {
        # the box around a label that runs along its arc
        turn <- abs(points[[i]][27, ] - points[[i]][24, ])
        turn <- turn / sqrt(sum(turn^2))
        s <- c(sum(s * turn), sum(s * rev(turn)))
      }
      out[[i]]$position <- position[i]
      out[[i]]$size <- s
      out[[i]]$center <- c(
        cx[i] + (0.5 - just[[1]][i]) * s[1],
        cy[i] + (0.5 - just[[2]][i]) * s[2]
      )
    }
    out
  }))
}

#' The boxes around the nodes of a path diagram, as `slide_labels()` takes them
#' @keywords internal
#' @noRd
path_boxes <- function(x) {
  nodes <- lapply(
    list(x@observed, x@latent, x@composites, x@errors, x@intercepts),
    # shapes of one class are measured all at once
    \(o) if (S7::S7_inherits(o, ob_shape_list)) S7::S7_data(o) else list(o)
  )
  nodes <- Filter(Negate(is.null), unlist(nodes, recursive = FALSE))
  do.call(rbind, lapply(nodes, \(o) {
    p <- lapply(c(0, 90, 180, 270), \(a) o@point_at(degree(a)))
    px <- lapply(p, \(q) q@x)
    py <- lapply(p, \(q) q@y)
    low <- \(v) do.call(pmin, v)
    high <- \(v) do.call(pmax, v)
    data.frame(
      box_x = (low(px) + high(px)) / 2,
      box_y = (low(py) + high(py)) / 2,
      width = high(px) - low(px),
      height = high(py) - low(py)
    )
  }))
}
