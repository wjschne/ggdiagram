# Path diagrams laid out by wave ----

# The gap between the nodes of neighboring waves, and between the two rows,
# when `layer_sep` is not given: enough for a label on a path between them
path_wave_sep <- 3.5

# Where the labels of two crossed paths are, from the start of each, so that
# they are clear of where the paths cross and in line with one another
path_wave_label_at <- 0.27

#' The variables measured in each wave
#'
#' @param pt a parameter table
#' @param waves `TRUE` to find the waves from the regressions, or a list with
#'   the names of the variables in each wave
#' @returns a character matrix with a row for each variable that is measured
#'   repeatedly and a column for each wave (`NA` where there is none)
#' @keywords internal
#' @noRd
path_wave_members <- function(pt, waves, call = rlang::caller_env()) {
  vars <- path_variables(pt)
  is_path <- pt$op == "~"
  how <- c(i = "Give {.arg waves} a list with the variables of each wave (e.g., {.code list(c(\"a1\", \"b1\"), c(\"a2\", \"b2\"))}).")
  if (rlang::is_list(waves)) {
    is_names <- vapply(waves, \(w) is.character(w) || all(is.na(w)), logical(1))
    if (length(waves) < 2 || !all(is_names) || length(unique(lengths(waves))) != 1) {
      cli::cli_abort(
        c(
          "The list in {.arg waves} must have the names of variables in two or more waves, as many in each.",
          i = "Use {.code NA} for a variable that is missing from a wave."
        ),
        call = call
      )
    }
    out <- vapply(waves, as.character, character(length(waves[[1]])))
    out <- matrix(out, ncol = length(waves))
    given <- out[!is.na(out)]
    unknown <- setdiff(given, vars)
    if (length(unknown) > 0) {
      cli::cli_abort("{.arg waves} has {cli::qty(length(unknown))}{?a variable/variables} that the model does not: {.val {unknown}}.", call = call)
    }
    if (anyDuplicated(given) > 0) {
      cli::cli_abort("{.arg waves} has {.val {unique(given[duplicated(given)])}} more than once.", call = call)
    }
  } else {
    regressions <- data.frame(from = pt$rhs[is_path], to = pt$lhs[is_path])
    # in the order of the whole model
    members <- vars[vars %in% unlist(regressions)]
    if (length(members) == 0) {
      cli::cli_abort(
        c("{.arg waves} needs a model with regressions ({.code ~}) from each wave to the next.", how),
        call = call
      )
    }
    at <- node_ranks(members, regressions, call = call)
    each <- unname(split(members, at))
    if (length(each) < 2 || length(unique(lengths(each))) != 1) {
      cli::cli_abort(
        c(
          "The waves of the model could not be found from its regressions.",
          x = "The variables that predict one another make {length(each)} step{?s}, with these numbers of variables: {lengths(each)}.",
          how
        ),
        call = call
      )
    }
    out <- each[[1]]
    for (w in each[-1]) {
      last <- if (is.matrix(out)) out[, ncol(out)] else out
      out <- cbind(out, w[path_wave_match(last, w)], deparse.level = 0)
    }
  }
  if (nrow(out) > 2) {
    cli::cli_abort(
      "{.arg waves} can lay out one or two variables in each wave, not {nrow(out)}.",
      call = call
    )
  }
  out
}

#' Which variables of a wave are those of the wave before, by their names
#' @returns the order of `now` in which each is most like that of `last`
#' @keywords internal
#' @noRd
path_wave_match <- function(last, now) {
  if (length(now) != 2) {
    return(seq_along(now))
  }
  d <- utils::adist(last, now)
  if (d[1, 2] + d[2, 1] < d[1, 1] + d[2, 2]) 2:1 else 1:2
}

#' The layout of a path diagram by wave
#'
#' Waves are columns and each variable keeps its row (PATH-2 in
#' `dev/PRINCIPLES.md`). The indicators of a variable are on the outer side of
#' its row, and a latent variable that spans the waves (e.g., a random
#' intercept) is beyond them. Each of these rows is a layer of the layout, so
#' that what is drawn along or between layers (aligned labels, paths that skip a
#' wave, and covariances of indicators) is as in other diagrams.
#' @param pt a parameter table
#' @param members a matrix from `path_wave_members()`
#' @param sizes the sizes of the nodes, as in `path_layout()`
#' @param node_sep,layer_sep,node_spacing,layer_spacing as in
#'   `ob_path_diagram()`: each `sep` is `NULL` if its `spacing` is given
#' @param wave_sep the gap between waves, and between the two rows
#' @returns a list of the layout (`lay`), as from `path_layout()`; the side of
#'   each variable that its variance is on (`outward`); and the latent
#'   variables that span the waves (`spanning`)
#' @keywords internal
#' @noRd
path_wave_layout <- function(
  pt,
  members,
  sizes,
  node_sep,
  layer_sep,
  node_spacing,
  layer_spacing,
  wave_sep = path_wave_sep,
  call = rlang::caller_env()
) {
  vars <- path_variables(pt)
  latents <- unique(pt$lhs[pt$op %in% path_indicator_ops])
  in_wave <- members[!is.na(members)]
  loadings <- pt[pt$op %in% path_indicator_ops, , drop = FALSE]
  row_of <- stats::setNames(row(members)[!is.na(members)], in_wave)
  wave_of <- stats::setNames(col(members)[!is.na(members)], in_wave)

  # the indicators of each variable, and the latent variables that span waves
  own <- loadings[loadings$lhs %in% in_wave & !(loadings$rhs %in% in_wave), , drop = FALSE]
  parent <- path_primary_parents(own, unique(own$rhs))
  spanning <- setdiff(latents, in_wave)
  spanning_row <- vapply(stats::setNames(spanning, spanning), \(f) {
    on <- loadings$rhs[loadings$lhs == f]
    on <- ifelse(on %in% in_wave, on, parent[on])
    rows <- unique(row_of[on])
    if (length(rows) == 1 && !is.na(rows)) as.integer(rows) else NA_integer_
  }, integer(1))
  unplaced <- c(
    setdiff(vars, c(in_wave, names(parent), spanning)),
    spanning[is.na(spanning_row) | duplicated(spanning_row)]
  )
  if (length(unplaced) > 0) {
    cli::cli_abort(
      c(
        "{.arg waves} has no place for {.val {unplaced}}.",
        i = "It lays out one or two variables in each wave, their indicators, and one latent variable for each that spans the waves (e.g., a random intercept)."
      ),
      call = call
    )
  }

  width <- stats::setNames(sizes$width, sizes$id)
  height <- stats::setNames(sizes$height, sizes$id)
  widest <- \(ids) max(0, width[ids])
  tallest <- \(ids) max(0, height[ids])
  # the distance between the centers of layers with nodes of these sizes
  apart <- function(a, b, sep = layer_sep) {
    if (is.null(layer_sep)) max(layer_spacing, (a + b) / 2 + path_min_sep) else (a + b) / 2 + sep
  }
  box <- widest(names(parent))
  step <- if (is.null(node_sep)) max(node_spacing, box + path_min_sep) else box + node_sep
  most <- max(0, table(parent))
  between <- max(
    apart(widest(in_wave), widest(in_wave), wave_sep),
    if (most > 1) (most - 1) * step + box + 4 * (step - box)
  )
  x <- (wave_of - 1) * between
  rows <- apart(tallest(in_wave), tallest(in_wave), wave_sep)
  # one row has its indicators below it, as other diagrams do
  up <- if (nrow(members) == 2) c(1, -1) else -1
  y <- if (nrow(members) == 2) up[row_of] * rows / 2 else 0 * row_of
  names(x) <- names(y) <- in_wave

  outward <- list()
  for (i in seq_len(nrow(members))) {
    outer <- 90 * up[i]
    mine <- in_wave[row_of == i]
    edge <- y[[mine[1]]]
    tall <- tallest(mine)
    boxes <- names(parent)[parent %in% mine]
    f <- spanning[spanning_row == i]
    if (length(boxes) > 0) {
      # (a single loading is as short as its gap, with its label on it)
      edge <- edge + up[i] * apart(tall, tallest(boxes), if (most == 1) wave_sep else layer_sep)
      tall <- tallest(boxes)
      for (v in mine) {
        k <- names(parent)[parent == v]
        x[k] <- x[[v]] + (seq_along(k) - (length(k) + 1) / 2) * step
        y[k] <- edge
        # beside the row, where paths do not run, if something is beyond it
        outward[k] <- if (length(f) > 0) 180 else outer %% 360
      }
    }
    for (v in mine) {
      # between the path from the wave before and the first of the loadings
      k <- c(names(parent)[parent == v], if (length(boxes) == 0) f)
      nearest <- if (length(k) == 0) {
        NA
      } else if (length(boxes) == 0) {
        90
      } else {
        atan2(abs(y[[k[1]]] - y[[v]]), min(x[k]) - x[[v]]) * 180 / pi
      }
      outward[[v]] <- if (is.na(nearest)) outer %% 360 else (up[i] * (180 + nearest) / 2) %% 360
    }
    if (length(f) > 0) {
      on <- loadings$rhs[loadings$lhs == f]
      x[[f]] <- mean(range(x[on]))
      # far enough that the outer loadings are not too flat
      y[[f]] <- edge + up[i] * max(apart(tall, height[[f]]), diff(range(x[on])) / 4)
      outward[[f]] <- outer %% 360
    }
  }
  x <- x - mean(range(x))
  y <- unname(y[names(x)])
  layers <- sort(unique(round(y, 6)))
  ids <- names(x)
  rank <- match(round(y, 6), layers)
  lay <- tibble::tibble(
    id = ids,
    type = path_variable_types(pt, ids),
    rank = rank,
    order = as.integer(stats::ave(x, rank, FUN = \(z) rank(z, ties.method = "first"))),
    x = unname(x),
    y = y
  ) |>
    dplyr::arrange(.data$rank, .data$order)
  list(lay = lay, outward = outward[lay$id], spanning = spanning)
}

#' Parameters fixed at 0, which a diagram by wave leaves out
#'
#' A random-intercept model has many: the residual variances of the observed
#' variables, and the covariances of the random intercepts with the first wave.
#' @param pt a parameter table, or a list of those of a model's groups, in
#'   which a parameter must be 0 in every group
#' @returns a logical vector: which variances and covariances are fixed at 0
#' @keywords internal
#' @noRd
path_fixed_zero <- function(pt) {
  if (!is.data.frame(pt)) {
    return(Reduce(`&`, lapply(pt, path_fixed_zero)))
  }
  none <- rep(NA_real_, nrow(pt))
  value <- pt[["est"]] %||% pt[["std.all"]] %||% none
  # The table of model syntax has no estimates. It has 0 for each variance that
  # was not written, too, so only what was written counts.
  written <- (pt[["user"]] %||% rep(0, nrow(pt))) == 1
  value <- ifelse(is.na(value) & written, pt[["ustart"]] %||% none, value)
  free <- pt[["free"]] %||% rep(0, nrow(pt))
  pt$op == "~~" & !is.na(value) & value == 0 & (is.na(free) | free == 0)
}

#' How the connectors of a diagram by wave are drawn
#'
#' Kept in their recipes as restyle() keeps its settings, so that restyle() can
#' change them.
#' @param x a path diagram with its recipes
#' @param members a matrix from `path_wave_members()`
#' @param spanning the latent variables that span the waves
#' @keywords internal
#' @noRd
path_wave_connectors <- function(x, members, spanning) {
  row_of <- \(v) row(members)[match(v, members)]
  wave_of <- \(v) col(members)[match(v, members)]
  pairs <- lapply(x@recipes, \(r) if (r$role == "regression") r$vars)
  joined <- vapply(pairs, \(v) paste(v, collapse = " "), character(1))
  for (id in names(x@recipes)) {
    r <- x@recipes[[id]]
    if (length(r$vars) != 2) {
      next
    }
    i <- row_of(r$vars)
    w <- wave_of(r$vars)
    settings <- list()
    if (r$role == "covariance" && !path_draws_arc(x, r)) {
      if (!anyNA(w) && w[1] == w[2]) {
        # straight down, between the paths to and from the wave
        top <- i == 1
        settings <- list(
          from = if (top[1]) "south" else "north",
          to = if (top[2]) "south" else "north",
          looseness = 0.02
        )
      } else if (all(r$vars %in% spanning)) {
        # around the last wave
        x@recipes[[id]]$first <- r$vars[which.max(x@layout$y[match(r$vars, x@layout$id)])]
        settings <- list(theta = 90, looseness = path_wave_around(x, r))
      }
    } else if (r$role == "regression" && !anyNA(w)) {
      if (i[1] != i[2] && abs(w[1] - w[2]) == 1) {
        across <- paste(members[i[2], w[1]], members[i[1], w[2]])
        if (across %in% joined) {
          x@recipes[[id]]$label_settings$position <- path_wave_label_at
        }
      } else if (i[1] == i[2]) {
        bend <- path_wave_skip(x, r$vars, last = i[1] == nrow(members))
        settings <- if (!is.null(bend)) list(arc_bend = bend) else list()
      }
    }
    x@recipes[[id]]$settings[names(settings)] <- settings
  }
  x
}

#' The arc of a path that skips a wave
#'
#' On the outer side of its row: halfway between the row and the indicators, if
#' there are any there, or as high as in other diagrams.
#' @param vars the ends of the path
#' @param last is it in the last row, whose outer side is below it?
#' @returns the `arc_bend`, or `NULL` for a path that skips no wave
#' @keywords internal
#' @noRd
path_wave_skip <- function(x, vars, last) {
  bend <- path_skip_bend(x, vars[1], vars[2])
  if (is.null(bend)) {
    return(NULL)
  }
  lay <- x@layout
  k <- match(vars, lay$id)
  tall <- \(rank) max(vapply(lay$id[lay$rank == rank], \(v) path_node(x, v)@bounding_box@height, numeric(1)))
  beyond <- lay$rank[k[1]] + if (last) -1 else 1
  if (beyond %in% lay$rank) {
    away <- abs(lay$y[match(beyond, lay$rank)] - lay$y[k[1]])
    middle <- (away + tall(lay$rank[k[1]]) / 2 - tall(beyond) / 2) / 2
    bend <- sign(bend) * min(2 * middle / abs(diff(lay$x[k])), 1)
  }
  if (last) -bend else bend
}

#' The looseness of a covariance that goes around the last wave
#'
#' The curve leaves both nodes straight to the right. At a share `t` of its way,
#' it is `4 * t * (1 - t)` of its depth to the right of them, and
#' `3 * t^2 - 2 * t^3` of the way down.
#' @keywords internal
#' @noRd
path_wave_around <- function(x, r) {
  lay <- x@layout
  k <- match(r$vars, lay$id)
  span <- abs(diff(lay$y[k]))
  edge <- \(v, at) path_node(x, v)@point_at(degree(at))
  start <- max(vapply(r$vars, \(v) edge(v, 0)@x, numeric(1)))
  t <- seq(0.02, 0.98, by = 0.02)
  down <- 3 * t^2 - 2 * t^3
  depth <- vapply(setdiff(lay$id, r$vars), \(v) {
    box <- path_node(x, v)@bounding_box
    from_top <- (max(lay$y[k]) - c(box@north@y, box@south@y)) / span
    near <- down >= min(from_top) - 0.02 & down <= max(from_top) + 0.02
    if (!any(near)) {
      return(0)
    }
    max((box@east@x + 0.8 - start) / (4 * t * (1 - t))[near])
  }, numeric(1))
  2 * max(depth, 1) / (0.75 * span)
}
