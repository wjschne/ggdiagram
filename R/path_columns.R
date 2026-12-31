# Path diagrams with their variables in two columns ----
#
# In one row, the effects of latent variables on one another are short straight
# arrows between neighbors and long arcs over everyone else, though they are
# compared. In two columns (causes, then what they affect), with the indicators
# outside, they are all straight.

# the gap between the columns, when `layer_sep` is not given: enough for
# labels on two paths that cross
path_columns_sep <- 3.6
# the least gap between the variables of a column, enough for a labeled path
path_columns_gap <- 1.9
# the gap between the groups of indicators in a column
path_columns_group_sep <- 1
# the gap between a covariance and the variables it passes, outside the
# covariances of neighbors, and how much longer loadings are to have room for it
path_columns_clearance <- 1.1
path_columns_arc_room <- 1.2
# the angles at which it leaves them, and those of neighbors within it do
path_columns_theta <- c(over = 65, within = 22)
# how far a label is from where a path crosses its own, as a share of the path
path_columns_label_clear <- 0.12
# the most variables in a column of a diagram that has columns by default
path_columns_most <- 2
# the most variables in a column that are tried in every order
path_columns_tried <- 6

#' Why a model cannot be laid out in columns
#' @param pt the parameter table
#' @param mods the moderations of the model
#' @returns a message, or `NULL` if it can be laid out
#' @keywords internal
#' @noRd
path_columns_problem <- function(pt, mods) {
  loadings <- pt[pt$op %in% path_indicator_ops, ]
  paths <- pt[pt$op == "~", ]
  if (nrow(loadings) == 0 || nrow(paths) == 0) {
    "It needs latent variables or composites, and regressions."
  } else if (nrow(mods) > 0) {
    "It has no place for moderators. With {.code moderators = FALSE}, products are variables."
  } else if (any(loadings$rhs %in% loadings$lhs)) {
    "It has no place for higher-order latent variables."
  } else if (anyDuplicated(loadings$rhs) > 0) {
    "Each indicator must load on one latent variable."
  } else if (any(c(paths$lhs, paths$rhs) %in% loadings$rhs)) {
    "Indicators cannot be in regressions."
  }
}

#' Whether a model is laid out in columns by default
#'
#' Small models in which a row would curve at least one path that is compared
#' with another. In larger ones, a column is so tall that its text is small.
#' @returns `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
path_columns_suit <- function(pt, mods) {
  if (!is.null(path_columns_problem(pt, mods)) || length(unique(pt$lhs[pt$op %in% path_indicator_ops])) < 2) {
    return(FALSE)
  }
  paths <- pt[pt$op == "~", ]
  main <- setdiff(path_variables(pt), pt$rhs[pt$op %in% path_indicator_ops])
  effects <- main %in% paths$lhs
  pairs <- pt[pt$op == "~~" & pt$lhs != pt$rhs, ]
  joined <- \(d) paste(pmin(d$lhs, d$rhs), pmax(d$lhs, d$rhs))
  # (paths both ways between two variables, or a covariance beside a path,
  # would lie on one another)
  sum(effects) <= path_columns_most && sum(!effects) %in% seq_len(path_columns_most) &&
    anyDuplicated(paths$lhs) > 0 && anyDuplicated(joined(paths)) == 0 &&
    !any(joined(pairs) %in% joined(paths)) &&
    all(c(pairs$lhs, pairs$rhs) %in% main) &&
    all((pairs$lhs %in% paths$lhs) == (pairs$rhs %in% paths$lhs))
}

#' The order of the variables in each column
#'
#' Few paths cross, few pass a variable of their own column, and those within
#' a column go down.
#' @param columns a list with the names of the variables in each column
#' @param paths a data frame of regressions, with columns `from` and `to`
#' @returns `columns`, each in its order from top to bottom
#' @keywords internal
#' @noRd
path_columns_order <- function(columns, paths) {
  column <- stats::setNames(rep(seq_along(columns), lengths(columns)), unlist(columns))
  within <- column[paths$from] == column[paths$to]
  cost <- function(columns) {
    # (centered, as the columns are)
    height <- unlist(lapply(unname(columns), \(v) {
      stats::setNames((length(v) + 1) / 2 - seq_along(v), v)
    }))
    from <- height[paths$from]
    to <- height[paths$to]
    slants <- which(!within)
    crossed <- outer(from[slants], from[slants], `-`) * outer(to[slants], to[slants], `-`) < 0
    moved <- unlist(Map(\(v, first) abs(match(v, first) - seq_along(v)), columns, first))
    10 * sum(crossed) / 2 + 6 * sum(abs(from - to)[within] - 1) + sum((from < to)[within]) +
      sum(abs(from - to)[!within]) + 0.01 * sum(moved)
  }
  orders <- function(v) {
    if (length(v) < 2) {
      return(list(v))
    }
    unlist(lapply(seq_along(v), \(i) lapply(orders(v[-i]), \(rest) c(v[i], rest))), recursive = FALSE)
  }
  first <- columns
  for (pass in 1:2) {
    for (k in which(lengths(columns) %in% 2:path_columns_tried)) {
      tried <- orders(first[[k]])
      costs <- vapply(tried, \(v) {
        columns[[k]] <- v
        cost(columns)
      }, numeric(1))
      columns[[k]] <- tried[[which.min(round(costs, 6))]]
    }
  }
  columns
}

#' Lay out a model in two columns
#'
#' Variables with no predictors are in the first column and all others in the
#' second. The indicators of each are on its outer side.
#' @param arc_room how much longer the loadings are if a covariance passes a
#'   latent variable
#' @param side_room the room for a variance or error node beside a variable
#' @param indicator_sep the gap between indicators, if not `node_sep`
#' @param column_sep the gap between the columns
#' @inheritParams path_wave_layout
#' @returns a list with the layout (`lay`) and the side of each variable's
#'   variance or error node (`outward`)
#' @keywords internal
#' @noRd
path_columns_layout <- function(
  pt,
  sizes,
  node_sep,
  layer_sep,
  node_spacing,
  layer_spacing,
  column_sep = path_columns_sep,
  arc_room = 0,
  side_room = 0
) {
  loadings <- pt[pt$op %in% path_indicator_ops, ]
  paths <- data.frame(from = pt$rhs, to = pt$lhs)[pt$op == "~", ]
  main <- setdiff(path_variables(pt), loadings$rhs)
  indicators <- lapply(stats::setNames(nm = main), \(v) loadings$rhs[loadings$lhs == v])
  ranks <- node_ranks(main, paths)
  is_effect <- main %in% paths$to
  columns <- list(main[!is_effect], main[is_effect][order(ranks[is_effect])])
  # (in a feedback loop, every variable may have a predictor)
  columns <- path_columns_order(Filter(length, columns), paths)
  latents <- unique(loadings$lhs)
  pairs <- pt[pt$op == "~~" & pt$lhs %in% latents & pt$rhs %in% latents, ]
  passes <- vapply(columns, \(v) {
    any(abs(match(pairs$lhs, v) - match(pairs$rhs, v)) > 1, na.rm = TRUE)
  }, logical(1))

  width <- stats::setNames(sizes$width, sizes$id)
  height <- stats::setNames(sizes$height, sizes$id)
  # the distance between the centers of columns with nodes of these widths
  apart <- function(a, b, sep) {
    if (is.null(layer_sep)) max(layer_spacing, (a + b) / 2 + path_min_sep) else (a + b) / 2 + sep
  }
  # from the center of each indicator to that of the one above it
  steps <- lapply(indicators, \(i) {
    halves <- (utils::head(height[i], -1) + height[i][-1]) / 2
    if (is.null(node_sep)) pmax(node_spacing, halves + path_min_sep) else halves + node_sep
  })
  # how far each variable and its indicators reach above and below its center
  half <- vapply(main, \(v) {
    i <- indicators[[v]]
    ends <- if (length(i) > 0) (height[[i[1]]] + height[[i[length(i)]]]) / 2 else 0
    max(height[[v]], sum(steps[[v]]) + ends) / 2
  }, numeric(1))
  gaps <- lapply(columns, \(v) {
    a <- utils::head(v, -1)
    b <- v[-1]
    # (variances of those in the middle are between them)
    gap <- if (length(v) > 2) max(path_columns_gap, side_room + 0.4) else path_columns_gap
    pmax(half[a] + half[b] + path_columns_group_sep, (height[a] + height[b]) / 2 + gap)
  })
  if (length(unique(lengths(gaps))) == 1) {
    # in rows
    gaps <- rep(list(do.call(pmax, lapply(gaps, unname))), length(gaps))
  }

  x <- y <- numeric(0)
  outward <- list()
  at <- 0
  for (k in seq_along(columns)) {
    v <- columns[[k]]
    if (k > 1) {
      at <- at + apart(max(width[columns[[k - 1]]]), max(width[v]), column_sep)
    }
    from_top <- cumsum(c(0, gaps[[k]]))
    x[v] <- at
    y[v] <- mean(range(from_top)) - from_top
    own <- unlist(indicators[v])
    out <- if (k == 1 && length(columns) > 1) -1 else 1
    for (f in v) {
      i <- indicators[[f]]
      if (length(i) > 0) {
        down <- cumsum(c(0, steps[[f]]))
        x[i] <- at + out * (apart(max(width[v]), max(width[own]), layer_sep) + arc_room * passes[k])
        y[i] <- y[[f]] + mean(range(down)) - down
        outward[i] <- if (out < 0) 180 else 0
      }
    }
  }
  for (v in columns) {
    for (f in v) {
      outward[[f]] <- if (length(v) > 1 && f == v[length(v)]) {
        270
      } else if (f == v[1]) {
        90
      } else {
        # clear of the paths of a variable between others
        ends <- c(paths$to[paths$from == f], paths$from[paths$to == f], indicators[[f]])
        used <- atan2(y[ends] - y[[f]], x[ends] - x[[f]]) * 180 / pi
        sides <- c(90, 270, 135, 45, 225, 315)
        clear <- vapply(sides, \(s) min(abs((used - s + 180) %% 360 - 180)), numeric(1))
        sides[if (clear[1] >= 45) 1 else which.max(round(clear))]
      }
    }
  }
  x <- x - mean(range(x))
  y <- y - mean(range(y))
  y <- y[names(x)]
  across <- match(round(x, 6), sort(unique(round(x, 6))))
  lay <- tibble::tibble(
    id = names(x),
    type = path_variable_types(pt, names(x)),
    rank = across,
    order = as.integer(stats::ave(-y, across, FUN = \(z) rank(z, ties.method = "first"))),
    x = unname(x),
    y = unname(y)
  ) |>
    dplyr::arrange(.data$rank, .data$order)
  list(lay = lay, outward = outward[lay$id])
}

#' Set how the connectors of a diagram in columns are drawn
#'
#' Covariances are on the side away from the effects, and those over other
#' latent variables pass close to them, before the indicators. The labels of
#' paths that cross are clear of where they do, as in diagrams by wave.
#' @param x an `ob_path_diagram`
#' @param sizes what `path_node_sizes()` gives
#' @returns `x`, with settings in its recipes
#' @keywords internal
#' @noRd
path_columns_connectors <- function(x, sizes) {
  lay <- x@layout
  row_of <- \(v) match(v, lay$id)
  roles <- vapply(x@recipes, \(r) r$role, character(1))
  slants <- Filter(\(r) diff(lay$rank[row_of(r$vars)]) != 0, x@recipes[roles == "regression"])
  ends <- lapply(slants, \(r) lay$y[row_of(r$vars)])
  across <- diff(range(lay$x[row_of(unlist(lapply(slants, \(r) r$vars)))]))
  half <- max(sizes$width[match(unlist(lapply(slants, \(r) r$vars)), sizes$id)]) / 2
  for (id in names(slants)) {
    e <- ends[[id]]
    apart <- lapply(ends, \(other) e - other)
    crossed <- Filter(\(d) prod(d) < 0, apart)
    if (length(crossed) > 0) {
      # the shares of the way between the centers at which it is crossed, and
      # those of the places its label could be
      at <- vapply(crossed, \(d) d[1] / (d[1] - d[2]), numeric(1))
      places <- c(path_wave_label_at, 0.5, 1 - path_wave_label_at)
      edge <- half / sqrt(across^2 + diff(e)^2)
      clear <- vapply(edge + places * (1 - 2 * edge), \(p) min(abs(p - at)), numeric(1))
      far <- clear > path_columns_label_clear
      x@recipes[[id]]$label_settings$position <- places[if (any(far)) which(far)[1] else which.max(clear)]
    }
  }
  first_column <- min(lay$rank[row_of(unlist(lapply(slants, \(r) r$vars)))])
  covariances <- Filter(
    \(r) r$role == "covariance" && !path_joins_errors(x, r) && !path_draws_arc(x, r) &&
      diff(lay$rank[row_of(r$vars)]) == 0,
    x@recipes
  )
  apart <- vapply(covariances, \(r) abs(diff(lay$order[row_of(r$vars)])), numeric(1))
  latent <- vapply(covariances, \(r) all(lay$type[row_of(r$vars)] %in% path_construct_types), logical(1))
  column <- vapply(covariances, \(r) lay$rank[row_of(r$vars[1])], numeric(1))
  for (i in seq_along(covariances)) {
    id <- names(covariances)[i]
    ab <- lay[row_of(covariances[[i]]$vars), ]
    # (a covariance bulges to the left of the way from its first variable)
    first <- if (column[[i]] == first_column) which.min(ab$y) else which.max(ab$y)
    x@recipes[[id]]$first <- ab$id[first]
    x@recipes[[id]]$unless_moved <- TRUE
    if (!latent[[i]] || !any(apart > 1 & latent & column == column[[i]])) {
      next
    }
    if (apart[[i]] == 1) {
      x@recipes[[id]]$settings$theta <- path_columns_theta[["within"]]
      next
    }
    # how far out the curve goes from where it leaves the variables
    half <- max(sizes$width[match(lay$id[lay$rank == column[[i]]], sizes$id)]) / 2
    theta <- path_columns_theta[["over"]] * pi / 180
    depth <- half + path_columns_clearance - half * sin(theta)
    span <- abs(diff(ab$y)) - 2 * half * cos(theta)
    x@recipes[[id]]$settings[c("theta", "looseness")] <- list(
      path_columns_theta[["over"]],
      2 * depth / (0.75 * sin(theta) * span) * path_maker_looseness(x@makers[[covariances[[i]]$maker]])
    )
    x@recipes[[id]]$label_settings$position <- path_wave_label_at
  }
  x
}
