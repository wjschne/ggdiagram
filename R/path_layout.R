# Layout ----

# The least distance between the edges of neighbors in a layer that a path
# joins, about that of default latent variables with two indicators each, so
# that those stay over their indicators
path_joined_sep <- 1.9

# Between loadings on both sides, the variances of a bifactor model's
# indicators are in the wedge between the general factor's loading on each
# indicator and that on the next. These are the room for them along the row; how
# far each is turned from the middle of the side, away from the general factor
# (degrees), less for error nodes, which are further out; how far its label is
# turned back (degrees); and how far the loading ends from the middle on the
# other side (a share of half of the side). Intercepts there need more room.
path_corner_room <- 0.5
path_corner_room_intercept <- 1.75
path_corner_turn <- 20
path_corner_turn_error <- 5
path_corner_label <- 40
path_corner_aim <- 0.5

# How far from a raised mediator the path that skips it is, along the layer
path_raised_clear <- 1.1

#' The mediators of a serial mediation model with two
#'
#' One predictor, two mediators, and one outcome, each in its own layer, with
#' a path that skips a layer. (A chain without one has only straight paths. With
#' more mediators, some paths would go through others.)
#' @param rnk the layer of each variable
#' @param regressions data frame with `from` and `to`
#' @returns the names of the mediators, or `NULL` for other models
#' @keywords internal
#' @noRd
path_serial_mediators <- function(rnk, regressions) {
  if (!identical(sort(as.integer(rnk)), 1:4)) {
    return(NULL)
  }
  if (!any(rnk[regressions$to] - rnk[regressions$from] > 1)) {
    return(NULL)
  }
  names(sort(rnk))[2:3]
}

#' The growth factors of a model, in order (PATH-19 in `dev/PRINCIPLES.md`)
#'
#' Growth factors load on the same indicators, and one of them, the intercept,
#' has loadings that are all fixed at the same number. The rest are in order of
#' the power of time (slope, acceleration, ...), read from their fixed loadings.
#' Those that are not powers of one another (e.g., the slopes of piecewise
#' growth, or loadings that are estimated) are in the order of the syntax.
#' @param pt a parameter table
#' @returns a list with the names of the factors of each process, in order
#' @keywords internal
#' @noRd
path_growth_factors <- function(pt) {
  ld <- pt[pt$op == "=~", , drop = FALSE]
  none <- rep(NA_real_, nrow(ld))
  # as fixed in the model, not standardized
  value <- as.numeric(ld[["est"]] %||% none)
  value <- ifelse(is.na(value), as.numeric(ld[["ustart"]] %||% none), value)
  value[(ld[["free"]] %||% rep(0, nrow(ld))) %in% setdiff(ld[["free"]], c(0, NA))] <- NA
  factors <- unique(ld$lhs)
  on <- lapply(stats::setNames(factors, factors), \(f) {
    k <- which(ld$lhs == f & !duplicated(paste(ld$lhs, ld$rhs)))
    stats::setNames(value[k], ld$rhs[k])
  })
  sets <- vapply(on, \(z) paste(sort(names(z)), collapse = "\r"), character(1))
  out <- lapply(unique(sets[duplicated(sets)]), \(set) {
    z <- on[sets == set]
    waves <- names(z[[1]])
    z <- lapply(z, \(i) i[waves])
    constant <- vapply(z, \(i) !anyNA(i) && i[1] != 0 && all(near_equal(i, i[1])), logical(1))
    if (length(waves) < 2 || sum(constant) != 1) {
      return(NULL)
    }
    rest <- names(z)[!constant]
    # the slope is the one that the others are powers of
    powers <- lapply(rest, \(s) {
      vapply(rest, \(f) if (f == s) 1 else path_time_power(z[[f]], z[[s]]), numeric(1))
    })
    known <- which(vapply(powers, \(p) all(is.finite(p)), logical(1)))
    if (length(known) > 0) {
      total <- vapply(powers[known], sum, numeric(1))
      rest <- rest[order(powers[[known[which.min(total)]]])]
    }
    c(names(z)[constant], rest)
  })
  Filter(Negate(is.null), out)
}

#' Which power of time the loadings of a growth factor are
#'
#' @param loadings the loadings of the factor
#' @param time those of the slope
#' @returns 2 or more if they are proportional to that power of `time`, or,
#'   just above it, if they are a polynomial of that degree (e.g., orthogonal
#'   contrasts); `NA` if neither
#' @keywords internal
#' @noRd
path_time_power <- function(loadings, time) {
  if (anyNA(loadings) || anyNA(time)) {
    return(NA_real_)
  }
  fits <- \(x) max(abs(stats::lm.fit(x, loadings)$residuals)) < 1e-4 * max(abs(loadings), 1e-8)
  degrees <- seq_len(length(unique(time)) - 1)[-1]
  for (p in degrees) {
    if (fits(cbind(time^p))) {
      return(p)
    }
  }
  for (p in degrees) {
    if (fits(outer(time, 0:p, `^`))) {
      return(p + 0.5)
    }
  }
  NA_real_
}

#' How far apart the waves of a growth model are, as are its factors (PATH-19)
#'
#' There is room between neighboring factors for their covariance and its
#' label, and in the line of labels above the waves for all the loadings,
#' which are evenly spaced there.
#' @param pt a parameter table
#' @param growth a list of growth factors from `path_growth_factors()`
#' @param sizes the sizes of the nodes, as in `path_layout()`
#' @param text the labels of the parameters in `pt`
#' @param em the size of the text, in the units of the layout
#' @param rows whether the layers are rows
#' @param side_room the room between neighbors in a middle layer, as in
#'   `path_layout()`
#' @returns a distance between centers
#' @keywords internal
#' @noRd
path_growth_step <- function(pt, growth, sizes, text, em, rows, side_room) {
  extent <- \(k) {
    z <- label_size_estimate(text[k], em = em)
    max(0, if (rows) z$width else z$height)
  }
  node <- if (rows) sizes$width else sizes$height
  steps <- vapply(growth, \(g) {
    of <- pt$lhs %in% g & pt$rhs %in% g & pt$lhs != pt$rhs
    near <- of & abs(match(pt$lhs, g) - match(pt$rhs, g)) == 1
    k <- near & pt$op == "~~"
    room <- max(
      path_min_sep,
      if (any(k)) path_growth_heads + extent(k),
      if (any(near & pt$op == "~")) path_joined_sep,
      # (their variances are between them if they have causes)
      if (length(g) > 2 && any(pt$op == "~" & pt$lhs %in% g)) side_room + path_min_sep
    )
    labels <- (length(g) + 1) * (extent(pt$op == "=~" & pt$lhs %in% g) + path_label_margin)
    max(max(node[sizes$id %in% g]) + room, min(labels, path_growth_most))
  }, numeric(1))
  max(steps)
}

# the room for the arrowheads of a short covariance beside its label, the most
# that the labels of loadings can spread the waves, and the height of the line
# of labels above the waves, with room for the arrowheads
path_growth_heads <- 0.7
path_growth_most <- 4
path_growth_clear <- 0.8
# with more waves than this, the row would be so wide that all is drawn small
path_growth_waves <- 6

#' The least distances between layers for growth factors
#'
#' The labels of their loadings are on one line, `1 / (1 + n)` of the way from
#' the waves to the `n` factors, where they are evenly spaced. It has to clear
#' the arrowheads. The loadings of many waves need more, or they are too flat.
#' @param lay a layout from `path_layout()`
#' @returns distances between the centers of each layer and the next
#' @inheritParams path_growth_step
#' @keywords internal
#' @noRd
path_growth_gaps <- function(pt, growth, lay, sizes, text, em) {
  rows <- path_direction(lay) %in% c("up", "down")
  ranks <- sort(unique(lay$rank))
  out <- numeric(length(ranks) - 1)
  at <- if (rows) lay$x else lay$y
  for (g in growth) {
    k <- pt$op == "=~" & pt$lhs %in% g
    waves <- match(pt$rhs[k], lay$id)
    factors <- match(pt$lhs[k], lay$id)
    label <- label_size_estimate(text[k], em = em)
    half <- max((if (rows) sizes$height else sizes$width)[match(lay$id[waves], sizes$id)]) / 2
    line <- half + path_growth_clear + max(if (rows) label$height else label$width) / 2
    r <- match(lay$rank[waves[1]], ranks)
    out[r] <- max(
      out[r],
      (length(g) + 1) * line,
      min(max(abs(at[waves] - at[factors])), path_most_layer_gap)
    )
  }
  out
}

#' The general factor of a bifactor model
#'
#' It loads on every indicator of all the other latent variables, of which
#' there are at least two. Its size in the sample does not matter, so that the
#' layout follows the model (PATH-2 in `dev/PRINCIPLES.md`). It has no other
#' relationships: across from the other variables, their paths would cross the
#' indicators.
#' @param pt a parameter table
#' @returns the name of the general factor, or `NULL` if there is none
#' @keywords internal
#' @noRd
path_general_factor <- function(pt) {
  ld <- pt[pt$op == "=~", , drop = FALSE]
  by <- split(ld$rhs, factor(ld$lhs, unique(ld$lhs)))
  # (indicators that are latent variables make a higher-order model)
  if (length(by) < 3 || any(ld$rhs %in% ld$lhs)) {
    return(NULL)
  }
  general <- names(by)[vapply(names(by), \(g) {
    all(unlist(by[names(by) != g]) %in% by[[g]])
  }, logical(1))]
  if (length(general) != 1) {
    return(NULL)
  }
  related <- pt$op != "=~" & pt$lhs != pt$rhs & !path_fixed_zero(pt)
  if (any(related & (pt$lhs == general | pt$rhs == general))) {
    return(NULL)
  }
  general
}

#' Positions of the variables of a lavaan model in a path diagram
#'
#' Variables are placed in layers (ranks). In a model with latent variables,
#' the layers follow the measurement model: indicators form the first layer,
#' each latent variable is one layer beyond its indicators, and observed
#' variables that are not indicators join the first-order latent variables.
#' The general factor of a bifactor model is before the first layer (layer 0),
#' centered under its indicators.
#' Those that only predict latent variables of the last layer are one layer
#' beyond it, so that causes and indicators are on opposite sides.
#' Regressions do not add layers; they order each layer, predictors before
#' outcomes (by the longest path), so a structural model reads along a row.
#' In a model without latent variables, variables with no predictors form
#' the first layer, and each outcome is one layer beyond its latest
#' predictor.
#'
#' Within the first layer, each latent variable's indicators are kept
#' together, in the order of their latent variables. Each later variable is
#' centered over its anchors: a latent variable over its primary indicators
#' (those that load most on it), growth factors over their part of the waves,
#' causes in the last layer over their outcomes,
#' other variables over their placed predictors, or else beside their neighbors
#' in the layer. Variables that would overlap are spread apart.
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param direction direction from the first layer to the last: `"up"`,
#'   `"right"`, `"down"`, or `"left"`. The default is `"up"` for models with
#'   latent variables and `"right"` for models without them.
#' @param node_spacing distance between the centers of neighboring variables in a
#'   layer
#' @param layer_spacing distance between layers
#' @param side_room extra distance between the centers of neighboring
#'   variables in a middle layer with three or more, so that the variances
#'   (or error nodes) of those between its ends, drawn to the side, fit
#' @param path_labels `NULL`, or a data frame of the labels of paths:
#'   `from`, `to`, their estimated `width` and `height` (see
#'   `label_size_estimate()`), and optionally their `position` along the visible
#'   part of the path, from `from` (0.5 if not given). Neighbors in a layer
#'   whose paths meet the same variable are spread so that their labels do
#'   not overlap; if any are, the result has the attribute `widened =
#'   TRUE`.
#' @param max_spacing the most that labels of paths can widen a layer's
#'   spacing to
#' @param roomy,roomy_spacing variables whose layers are spaced at least
#'   `roomy_spacing` apart (variables with intercepts beside their
#'   variances)
#' @param sizes `NULL`, or a data frame of the sizes of the nodes: `id`,
#'   `width`, and `height`. With sizes, neighbors in a layer, and
#'   neighboring layers, are spread so that their nodes do not overlap.
#' @param node_sep,layer_sep `NULL`, or the distance between the edges of
#'   neighbors in a layer, and between neighboring layers (with `sizes`).
#'   Given, it replaces `node_spacing` (or `layer_spacing`): a layer is spaced by
#'   its widest node plus `node_sep`. Not given, `node_spacing` is the least distance
#'   between centers, widened where nodes would come closer than
#'   `path_min_sep`.
#' @param layer_gaps `NULL`, or the least distance between the centers of each
#'   layer and the next (see `path_layer_gaps()`)
#' @param growth_step `NULL`, or the least distance between the centers of the
#'   waves of a growth model, whose factors are then as far apart as the waves
#'   are (see `path_growth_step()`)
#' @param passed the least distance between the nodes of a layer, named by its
#'   variables (see `path_passed()` and `path_faced()`)
#' @returns a tibble with one row per variable: `id` (name), `type`
#'   (`"observed"`, `"latent"`, or `"composite"`), `rank` (layer, from 1), `order` (place in
#'   its layer, from 1), and `x` and `y` (center)
#' @keywords internal
#' @noRd
path_layout <- function(
  model,
  direction = NULL,
  node_spacing = 2.75,
  layer_spacing = 3.5,
  side_room = 0,
  path_labels = NULL,
  max_spacing = Inf,
  roomy = character(0),
  roomy_spacing = 0,
  sizes = NULL,
  node_sep = NULL,
  layer_sep = NULL,
  layer_gaps = NULL,
  growth_step = NULL,
  passed = numeric(0)
) {
  call <- rlang::current_env()
  pt <- path_partable(model, call = call)

  latents <- unique(pt$lhs[pt$op %in% path_indicator_ops])
  vars <- path_variables(pt)
  type <- path_variable_types(pt, vars)

  loadings <- data.frame(
    from = pt$rhs[pt$op %in% path_indicator_ops],
    to = pt$lhs[pt$op %in% path_indicator_ops]
  )
  # the general factor of a bifactor model is placed after the rest, on the
  # other side of the indicators
  indicators <- unique(loadings$from)
  general <- path_general_factor(pt)
  loadings <- loadings[!(loadings$to %in% general), , drop = FALSE]
  regressions <- data.frame(
    from = pt$rhs[pt$op == "~"],
    to = pt$lhs[pt$op == "~"]
  )
  edges <- rbind(loadings, regressions)
  # structural order: predictors before outcomes. The variables of a
  # feedback loop are together (see path_loops.R).
  sr <- node_ranks(vars, regressions, call = call)
  loop <- edge_loops(vars, regressions)
  if (length(latents) > 0) {
    rnk <- node_ranks(vars, loadings, loops = FALSE, call = call)
    rnk[vars %in% general] <- 0L
    rnk[!(vars %in% c(latents, indicators))] <- 2L
    # observed causes of the last latent variables are beyond them, across from
    # the indicators. Beyond latent variables with a later layer, their paths
    # would go through it.
    causes <- setdiff(regressions$from, c(regressions$to, latents, indicators))
    beyond <- vapply(causes, \(v) {
      outcomes <- regressions$to[regressions$from == v]
      all(outcomes %in% latents) && all(rnk[match(outcomes, vars)] == max(rnk))
    }, logical(1))
    causes <- causes[beyond]
    rnk[vars %in% causes] <- max(rnk) + 1L
  } else {
    rnk <- sr
    causes <- character(0)
  }
  # a feedback loop with nothing before or after it is the only layer: a row
  # by default
  one_loop <- max(rnk) == 1 && nrow(regressions) > 0
  if (is.null(direction)) {
    direction <- if (length(latents) > 0 || one_loop) "up" else "right"
  }
  direction <- rlang::arg_match(
    direction,
    c("up", "right", "down", "left"),
    error_call = call
  )
  # place in reading order: structural order, then the syntax, with the
  # variables of a loop together
  # (growth factors by the power of time, whatever their order in the syntax,
  # unless one predicts another)
  growth <- lapply(path_growth_factors(pt), \(g) g[order(sr[match(g, vars)])])
  written <- seq_along(vars)
  for (g in growth) {
    k <- match(g, vars)
    written[k] <- sort(k)
  }
  in_order <- vars[order(sr, stats::ave(written, loop, FUN = min), written)]
  for (l in unique(loop[duplicated(loop)])) {
    k <- loop[in_order] == l
    in_order[k] <- path_loop_order(in_order[k], regressions)
  }
  reading <- stats::setNames(match(vars, in_order), vars)

  # the extents of the nodes along their layer and across it (toward the
  # next layer): width and height if the layers are rows, the reverse if
  # they are columns. Without sizes, the default nodes are assumed.
  default_half <- ifelse(vars %in% latents, path_latent_half, path_observed_half)
  along <- stats::setNames(rep(NA_real_, length(vars)), vars)
  across <- stats::setNames(2 * default_half, vars)
  if (!is.null(sizes)) {
    k <- match(vars, sizes$id)
    rows <- direction %in% c("up", "down")
    along[] <- if (rows) sizes$width[k] else sizes$height[k]
    measured <- if (rows) sizes$height[k] else sizes$width[k]
    across[!is.na(measured)] <- measured[!is.na(measured)]
  }
  # the least distance between the centers of neighbors in a layer
  fit_layer <- function(layer, s) {
    widest <- suppressWarnings(max(along[layer], na.rm = TRUE))
    if (!is.finite(widest)) {
      return(s)
    }
    if (is.null(node_sep)) max(s, widest + path_min_sep) else widest + node_sep
  }
  # neighbors joined by a path have room for it and its label. Those of a
  # feedback loop, with paths both ways, are as far apart as layers are.
  joined_gap <- function(layer, gaps) {
    for (i in seq_along(gaps)) {
      pair <- layer[i + 0:1]
      if (any(regressions$from %in% pair & regressions$to %in% pair)) {
        half <- along[pair] / 2
        missing <- is.na(half)
        half[missing] <- (default_half[match(pair, vars)])[missing]
        sep <- if (loop[[pair[1]]] == loop[[pair[2]]]) {
          layer_sep %||% diagram_option("layer_sep")
        } else {
          path_joined_sep
        }
        gaps[i] <- max(gaps[i], sum(half) + sep)
      }
    }
    gaps
  }
  # where each layer is, from the first: `layer_spacing` apart, or farther
  # if the nodes of neighboring layers would come closer than the least
  # gap; with `layer_sep`, the tallest nodes of neighboring layers are that
  # far apart
  ranks <- sort(unique(rnk))
  rank_gap <- vapply(seq_along(ranks)[-1], \(i) {
    reach <- max(across[rnk == ranks[i - 1]]) / 2 + max(across[rnk == ranks[i]]) / 2
    if (!is.null(layer_sep)) {
      reach + layer_sep
    } else if (!is.null(sizes)) {
      max(layer_spacing, reach + path_min_sep)
    } else {
      layer_spacing
    }
  }, numeric(1))
  if (!is.null(layer_gaps)) {
    rank_gap <- pmax(rank_gap, layer_gaps)
  }
  rank_pos <- stats::setNames(cumsum(c(0, rank_gap)), ranks)
  pos_of <- \(v) rank_pos[[as.character(rnk[[v]])]]

  primary <- path_primary_parents(pt[!(pt$op == "=~" & pt$lhs %in% general), , drop = FALSE], vars)
  # growth factors share their indicators, which stay in the order of the
  # waves. Each is over its part of them, from the first factor to the last
  shared_by <- list()
  for (g in growth) {
    waves <- unique(loadings$from[loadings$to == g[1]])
    primary[waves] <- g[1]
    part <- length(waves) / length(g)
    for (k in seq_along(g)) {
      shared_by[[g[k]]] <- waves[seq(floor((k - 1) * part) + 1, ceiling(k * part))]
    }
  }
  anchors <- lapply(stats::setNames(vars, vars), \(v) {
    if (v %in% names(shared_by)) {
      return(shared_by[[v]])
    }
    if (v %in% latents) {
      a <- names(primary)[!is.na(primary) & primary == v]
      if (length(a) > 0) {
        return(a)
      }
    }
    if (v %in% causes) {
      return(edges$to[edges$from == v])
    }
    edges$from[edges$to == v]
  })

  # place along the layer (u), layer by layer
  u <- stats::setNames(rep(NA_real_, length(vars)), vars)
  first <- vars[rnk == 1]
  # keep each latent variable's indicators together, in the reading order
  # of their latent variables
  key <- ifelse(
    is.na(primary[first]),
    reading[first],
    reading[primary[first]]
  )
  first <- first[order(key, match(first, vars))]
  # the room the labels of paths need between neighbors (along the layer,
  # a label takes its width if the layers are rows, its height if columns)
  label_gap <- function(layer, base) {
    if (is.null(path_labels) || nrow(path_labels) == 0 || length(layer) < 2) {
      return(rep(base, max(length(layer) - 1, 0)))
    }
    extent <- if (direction %in% c("up", "down")) {
      path_labels$width
    } else {
      path_labels$height
    }
    half <- across / 2
    position <- path_labels$position %||% rep(0.5, nrow(path_labels))
    # for each path of `v`: the node at its other end, the label's extent,
    # and where the label is along the visible part of the path, as a share
    # from that other node
    ends <- function(v) {
      hit <- which(path_labels$from == v | path_labels$to == v)
      from_other <- path_labels$to[hit] == v
      data.frame(
        other = ifelse(from_other, path_labels$from[hit], path_labels$to[hit]),
        extent = extent[hit],
        q = ifelse(from_other, position[hit], 1 - position[hit])
      )
    }
    need <- vapply(seq_len(length(layer) - 1), \(i) {
      a <- layer[i]
      b <- layer[i + 1]
      ea <- ends(a)
      eb <- ends(b)
      shared <- intersect(ea$other, eb$other)
      shared <- shared[rnk[shared] != rnk[a]]
      need <- vapply(shared, \(p) {
        gap <- abs(pos_of(p) - pos_of(a))
        visible <- gap - half[[p]] - max(half[[a]], half[[b]])
        ia <- match(p, ea$other)
        ib <- match(p, eb$other)
        # the labels' share of the way from p to the layer, along which they
        # spread apart as the paths do
        t <- (half[[p]] + min(ea$q[ia], eb$q[ib]) * visible) / gap
        ((ea$extent[ia] + eb$extent[ib]) / 2 + path_label_margin) / t
      }, numeric(1))
      max(c(base, need))
    }, numeric(1))
    if (any(need > base)) {
      widened <<- TRUE
    }
    # one spacing for the whole layer, so that it stays even
    rep(max(base, min(max(need), max_spacing)), length(layer) - 1)
  }
  widened <- FALSE
  # (the labels of growth factors' loadings have a line of their own)
  spaced <- if (!is.null(growth_step)) growth
  path_labels <- path_labels[!(path_labels$from %in% unlist(spaced) & path_labels$to %in% indicators), , drop = FALSE]
  # the spacing of a layer before labels: fitted to its nodes, with room
  # for intercepts beside variances, and `extra` for the variances of a
  # middle layer
  base_spacing <- function(layer, s, extra = 0) {
    fitted <- fit_layer(layer, s) + extra
    if (any(layer %in% names(passed))) {
      widest <- max(ifelse(is.na(along[layer]), across[layer], along[layer]))
      fitted <- max(fitted, widest + max(passed[intersect(layer, names(passed))]))
    }
    if (!any(layer %in% roomy)) {
      return(fitted)
    }
    if (is.null(node_sep)) max(fitted, roomy_spacing) else fitted + (roomy_spacing - node_spacing)
  }
  # (for the variances between the general factor's loadings)
  corner_room <- if (is.null(general) || side_room == 0) {
    0
  } else if (any(first %in% roomy)) {
    path_corner_room_intercept
  } else {
    path_corner_room
  }
  first_gaps <- joined_gap(first, label_gap(first, base_spacing(first, node_spacing, corner_room)))
  for (g in spaced) {
    waves <- first %in% loadings$from[loadings$to == g[1]]
    within <- waves[-1] & waves[-length(waves)]
    first_gaps[within] <- max(first_gaps[within], growth_step)
  }
  u[first] <- cumsum(c(0, first_gaps))
  if (!is.null(general)) {
    u[general] <- mean(range(u[first]))
  }
  last_rank <- max(rnk)
  for (r in sort(unique(rnk[rnk > 1]))) {
    layer <- vars[rnk == r]
    layer <- layer[order(reading[layer])]
    wanted <- vapply(layer, \(v) {
      a <- anchors[[v]]
      a <- a[!is.na(u[a])]
      if (length(a) == 0) NA_real_ else mean(u[a])
    }, numeric(1))
    # growth factors are as far apart as their waves, and centered over them
    # (PATH-19 in `dev/PRINCIPLES.md`)
    for (g in spaced) {
      if (all(g %in% layer)) {
        waves <- sort(u[loadings$from[loadings$to == g[1]]])
        wanted[match(g, layer)] <- mean(range(waves)) +
          (seq_along(g) - (length(g) + 1) / 2) * min(diff(waves))
      }
    }
    # variables with no placed anchors go beside their neighbors in reading
    # order, far enough that those with anchors keep their places
    step <- joined_gap(layer, rep(fit_layer(layer, node_spacing), length(layer) - 1))
    if (all(is.na(wanted))) {
      wanted <- cumsum(c(0, step))
    }
    for (i in seq_along(wanted)[-1]) {
      if (is.na(wanted[i]) && !is.na(wanted[i - 1])) {
        wanted[i] <- wanted[i - 1] + step[i - 1]
      }
    }
    for (i in rev(seq_along(wanted))[-1]) {
      if (is.na(wanted[i]) && !is.na(wanted[i + 1])) {
        wanted[i] <- wanted[i + 1] - step[i]
      }
    }
    # in a middle layer, the variances of the variables between its ends go
    # to the side, between neighbors
    extra <- 0
    if (r < last_rank && length(layer) >= 3) {
      # latent variables (circles) are wider than observed ones; measured
      # nodes (with `node_sep`) need no allowance for that
      extra <- side_room +
        if (any(layer %in% latents) && is.null(node_sep)) 0.5 else 0
    }
    # the variables of a loop trade places, so that neighbors in the loop
    # are side by side
    for (l in unique(loop[layer][duplicated(loop[layer])])) {
      k <- which(loop[layer] == l)
      best <- path_loop_order(layer[k][order(wanted[k])], regressions)
      wanted[match(best, layer)] <- sort(wanted[k])
    }
    o <- order(wanted)
    gaps <- joined_gap(layer[o], label_gap(layer[o], base_spacing(layer, node_spacing, extra)))
    for (g in spaced) {
      own <- layer[o] %in% g
      own <- own[-1] & own[-length(own)]
      gaps[own] <- pmin(gaps[own], diff(sort(wanted[layer %in% g]))[1])
    }
    u[layer] <- path_spread(wanted, gaps)
  }

  # the two mediators of serial mediation are beside the line from the
  # predictor to the outcome, so that every path is straight
  raised <- if (length(latents) == 0) path_serial_mediators(rnk, regressions)
  if (length(raised) > 0) {
    half <- ifelse(is.na(along[raised]), across[raised], along[raised]) / 2
    u[raised] <- u[raised] - 2 * (max(half) + path_raised_clear)
  }

  # order within each layer, and center the whole diagram on 0
  ord <- stats::ave(u, rnk, FUN = \(z) rank(z, ties.method = "first"))
  u <- u - mean(range(u))
  v <- unname(rank_pos[as.character(rnk)])
  xy <- switch(
    direction,
    up = list(x = u, y = v),
    down = list(x = u, y = -v),
    right = list(x = v, y = -u),
    left = list(x = -v, y = -u)
  )

  lay <- tibble::tibble(
    id = vars,
    type = type,
    rank = as.integer(rnk),
    order = as.integer(ord),
    x = unname(xy$x),
    y = unname(xy$y)
  ) |>
    dplyr::arrange(.data$rank, .data$order) |>
    structure(widened = widened)
  if (one_loop) {
    # (it cannot be read back from one layer)
    attr(lay, "direction") <- direction
  }
  if (length(latents) == 0) {
    attr(lay, "arced") <- if (length(raised) > 0) {
      # (their variances are on the side away from the paths)
      list(first = raised, last = character(0))
    } else {
      path_arced(lay, regressions)
    }
  }
  lay
}

#' The variables that paths pass between on their way to a later layer
#'
#' A path that skips a layer curves away from the variables it would go
#' through. Two or more need room between those variables, or their curves cut
#' the corners of the nodes, and cross where their labels are.
#' @param lay as made by `path_layout()`
#' @param regressions a data frame of paths: `from` and `to`
#' @returns the names of the variables in the layers that need more room
#' @keywords internal
#' @noRd
path_passed <- function(lay, regressions) {
  u <- stats::setNames(if (path_direction(lay) %in% c("up", "down")) lay$x else lay$y, lay$id)
  r <- stats::setNames(lay$rank, lay$id)
  from <- r[regressions$from]
  to <- r[regressions$to]
  out <- character(0)
  for (i in unique(lay$rank)) {
    layer <- sort(u[r == i])
    skips <- which(pmin(from, to) < i & pmax(from, to) > i)
    if (length(layer) < 2 || length(skips) < 2) {
      next
    }
    # where a straight path would be at this layer
    share <- (i - from[skips]) / (to[skips] - from[skips])
    at <- (1 - share) * u[regressions$from[skips]] + share * u[regressions$to[skips]]
    # (paths beyond the first or last variable go around the layer)
    beyond <- mean(diff(layer)) / 2
    if (sum(at > min(layer) - beyond & at < max(layer) + beyond) > 1) {
      out <- c(out, names(layer))
    }
  }
  out
}

# the distance between the edges of variables that paths pass between, with
# which the paths from two variables to one are straight
path_passed_sep <- 2

# the same for neighbors joined by a covariance between their facing sides,
# besides its label (or besides twice the label, if a path passes between
# them, so that the label is clear of that path)
path_faced_sep <- c(alone = 1.35, crossed = 2)
# the least distance at which it is drawn there
path_faced_least <- 1.6

#' Mediators joined by a covariance, which need room for it between them
#'
#' In a layer between others, the sides of the variables are where paths
#' arrive and leave, so a covariance of neighbors goes between them (see
#' `path_cov_faces()`).
#' @param pt the parameter table
#' @param size a data frame with the `width` and `height` of the label of each
#'   row of `pt`
#' @inheritParams path_passed
#' @returns the least distance between the nodes, named by the variables of
#'   the layers that need it
#' @keywords internal
#' @noRd
path_faced <- function(lay, regressions, pt, size) {
  rows <- path_direction(lay) %in% c("up", "down")
  u <- stats::setNames(if (rows) lay$x else lay$y, lay$id)
  is_pair <- pt$op == "~~" & pt$lhs != pt$rhs
  r <- stats::setNames(lay$rank, lay$id)
  pairs <- pt[is_pair, c("lhs", "rhs")]
  label <- size[[if (rows) "width" else "height"]][is_pair]
  out <- numeric(0)
  for (i in seq_len(nrow(pairs))) {
    a <- pairs$lhs[i]
    b <- pairs$rhs[i]
    joined <- any(regressions$from %in% c(a, b) & regressions$to %in% c(a, b))
    if (joined || !path_between_layers(lay, a, b)) {
      next
    }
    layer <- lay$id[lay$rank %in% r[[a]]]
    if (path_skipped(lay, a, b) > 0) {
      if (any(lay$type %in% path_construct_types) || path_within_layer(lay, a, regressions$from, regressions$to)) {
        next
      }
      # (around the variables between them: `path_cov_goes_around()`)
      out[layer] <- max(path_faced_least + 0.05, out[intersect(layer, names(out))])
      next
    }
    from <- regressions$from
    to <- regressions$to
    share <- (r[[a]] - r[from]) / (r[to] - r[from])
    at <- (1 - share) * u[from] + share * u[to]
    crossed <- any(share > 0 & share < 1 & at > min(u[c(a, b)]) & at < max(u[c(a, b)]), na.rm = TRUE)
    sep <- if (crossed) 2 * label[i] + path_faced_sep[["crossed"]] else label[i] + path_faced_sep[["alone"]]
    out[layer] <- max(sep, out[intersect(layer, names(out))])
  }
  out
}

# how much farther apart layers are if a covariance goes around a variable of
# one of them, and for each more variable that it goes around
path_around_room <- c(first = 0.8, more = 0.5)

#' Room beside mediators for a covariance that goes around some of them
#'
#' It crosses their paths to the next layer, whose labels need more room. The
#' layer before is as far away, so that the mediators stay in the middle.
#' @inheritParams path_faced
#' @returns the least distance between each layer and the next, or `NULL` if
#'   no covariance goes around a mediator
#' @keywords internal
#' @noRd
path_around_gaps <- function(pt, lay) {
  pairs <- pt[pt$op == "~~" & pt$lhs != pt$rhs, c("lhs", "rhs")]
  if (any(lay$type %in% path_construct_types) || nrow(pairs) == 0) {
    return(NULL)
  }
  rows <- path_direction(lay) %in% c("up", "down")
  ranks <- sort(unique(lay$rank))
  at <- vapply(ranks, \(r) (if (rows) lay$y else lay$x)[match(r, lay$rank)], numeric(1))
  extra <- numeric(length(ranks) - 1)
  is_path <- pt$op == "~"
  for (i in seq_len(nrow(pairs))) {
    a <- pairs$lhs[i]
    b <- pairs$rhs[i]
    skipped <- path_skipped(lay, a, b)
    within <- path_within_layer(lay, a, pt$rhs[is_path], pt$lhs[is_path])
    if (skipped > 0 && path_between_layers(lay, a, b) && !within) {
      k <- match(lay$rank[lay$id == a], ranks)
      more <- path_around_room[["first"]] + path_around_room[["more"]] * (skipped - 1)
      extra[c(k - 1, k)] <- pmax(extra[c(k - 1, k)], more)
    }
  }
  if (any(extra > 0)) abs(diff(at)) + extra
}

#' Whether a path joins two variables of the layer of `v`
#' @param from,to the variables at the ends of each path
#' @keywords internal
#' @noRd
path_within_layer <- function(lay, v, from, to) {
  layer <- lay$id[lay$rank %in% lay$rank[lay$id == v]]
  any(from %in% layer & to %in% layer)
}

#' Whether two variables are in one layer, between other layers
#' @keywords internal
#' @noRd
path_between_layers <- function(lay, a, b) {
  r <- lay$rank[match(c(a, b), lay$id)]
  !anyNA(r) && r[1] == r[2] && r[1] > min(lay$rank, na.rm = TRUE) && r[1] < max(lay$rank, na.rm = TRUE)
}

#' The parameter table a path diagram is drawn from
#'
#' Keeps loadings, regressions, and (co)variances, and stops for what the
#' first version cannot draw: several groups or levels.
#' @keywords internal
#' @noRd
path_partable <- function(model, call = rlang::caller_env()) {
  pt <- if (is.character(model)) {
    path_syntax_partable(model, call = call)
  } else {
    as.data.frame(as_partable(model, arg = "model", call = call)) |>
      path_std_intervals(model)
  }
  # whether each parameter was written in the model syntax (lavaan's
  # `user`) and whether it was estimated (`free`), which the estimates of a
  # fit do not record
  if (inherits(model, "lavaan")) {
    full <- as.data.frame(lavaan::parTable(model))
    key <- \(d) paste(d$lhs, d$op, d$rhs)
    for (col in c("user", "free")) {
      if (!(col %in% names(pt))) {
        pt[[col]] <- full[[col]][match(key(pt), key(full))]
      }
    }
  }
  # (ob_path_diagram() makes a diagram for each group)
  if ("group" %in% names(pt) && length(setdiff(unique(pt$group), 0)) > 1) {
    cli::cli_abort(
      c(
        "Path diagrams of models with several groups are not supported yet.",
        i = "Fit or draw one group at a time."
      ),
      call = call
    )
  }
  if ("level" %in% names(pt) && length(setdiff(unique(pt$level), 0)) > 1) {
    cli::cli_abort(
      "Path diagrams of multilevel models are not supported yet.",
      call = call
    )
  }
  intercepts <- pt[pt$op == "~1", , drop = FALSE]
  pt <- pt[pt$op %in% c(path_directed_ops, "~~"), , drop = FALSE]
  # intercepts are kept apart, so that they do not enter the layout
  attr(pt, "intercepts") <- intercepts
  attr(pt, "shared") <- NULL
  if (nrow(pt) == 0) {
    cli::cli_abort(
      "{.arg model} has no loadings ({.code =~}), weights ({.code <~}), regressions ({.code ~}), or covariances ({.code ~~}) to draw.",
      call = call
    )
  }
  pt
}

#' The parameter table of lavaan model syntax
#'
#' Coefficients written in the syntax (e.g., `F =~ .7*x1`) become estimates.
#' If every loading, regression, and covariance has one, and all are from -1
#' to 1, they are taken as standardized, and the model is completed with
#' `simstandard::model_complete()`, which adds the variances that make them
#' so; the values are then the standardized estimates (`std.all`). Other
#' coefficients are shown as given (`est`), and syntax without coefficients
#' gives a table without estimates.
#' @keywords internal
#' @noRd
path_syntax_partable <- function(model, complete = TRUE, call = rlang::caller_env()) {
  model <- paste(model, collapse = "\n")
  parse_syntax <- function(m) {
    tryCatch(
      as.data.frame(lavaan::lavaanify(m)),
      error = function(e) {
        cli::cli_abort(
          "{.arg model} must be valid lavaan model syntax.",
          parent = e,
          call = call
        )
      }
    )
  }
  pt <- parse_syntax(model)
  structural <- pt$op %in% path_directed_ops | (pt$op == "~~" & pt$lhs != pt$rhs & (pt$user == 1 | !any(pt$op == "<~")))
  # intercepts written in the syntax (e.g., `y ~ 2*1`) show their values,
  # but do not decide whether the model is standardized
  written <- pt$op == "~1" & pt$user == 1
  values <- pt$ustart[structural]
  if (length(values) == 0 || all(is.na(values))) {
    return(pt)
  }
  standardized <- complete && !anyNA(values) && all(abs(values) <= 1)
  if (!standardized) {
    pt$est <- ifelse(structural | written, pt$ustart, NA_real_)
    attr(pt, "fixed_coefficients") <- TRUE
    return(pt)
  }
  # Syntax that sets its own variances is not completed. Those it does not
  # write are unknown (lavaan's table has 0 for them).
  own_variances <- pt$op == "~~" & pt$lhs == pt$rhs & pt$user == 1 &
    !is.na(pt$ustart)
  # Weights are left out of what simstandard completes: a composite whose
  # indicators are nowhere else in the model is like any other predictor.
  weights <- pt[pt$op == "<~", , drop = FALSE]
  others <- pt[pt$user == 1 & pt$op %in% c("=~", "~", "~~"), , drop = FALSE]
  of_parts <- pt[pt$op == "~~" & pt$user != 1 & pt$lhs %in% weights$rhs & pt$rhs %in% weights$rhs, , drop = FALSE]
  of_parts$ustart <- ifelse(of_parts$lhs == of_parts$rhs, 1, NA_real_)
  apart <- nrow(others) > 0 && !any(weights$rhs %in% c(others$lhs, others$rhs, weights$lhs))
  if (any(own_variances) || (nrow(weights) > 0 && !apart)) {
    unwritten <- pt$op == "~~" & pt$lhs == pt$rhs & pt$user != 1
    pt$ustart[unwritten] <- NA_real_
    pt$est <- pt$ustart
    pt$std.all <- pt$ustart
    return(pt)
  }
  # simstandard completes models without intercepts, and takes a defined
  # effect (`ind := a*b`) for a variable, so the syntax is written again
  # without them, and the intercepts are added back after
  intercepts <- pt[written, , drop = FALSE]
  if (!all(pt$op %in% c("=~", "~", "~~"))) {
    kept <- pt$user == 1 & pt$op %in% c("=~", "~", "~~")
    model <- paste0(
      pt$lhs[kept], " ", pt$op[kept], " ",
      ifelse(is.na(pt$ustart[kept]), "", paste0(pt$ustart[kept], "*")),
      pt$rhs[kept],
      collapse = "\n"
    )
  }
  rlang::check_installed(
    "simstandard",
    reason = "to complete a model with standardized coefficients.",
    call = call
  )
  completed <- tryCatch(
    simstandard::model_complete(model),
    error = function(e) {
      cli::cli_abort(
        c(
          "{.arg model} has standardized coefficients, but {.fn simstandard::model_complete} could not complete it.",
          i = "Check that the coefficients imply variances no greater than 1."
        ),
        parent = e,
        call = call
      )
    }
  )
  key <- \(d) paste(d$lhs, d$op, d$rhs)
  before <- key(pt)
  labels <- pt$label[match(key(parse_syntax(completed)), before)]
  pt <- parse_syntax(completed)
  pt$label <- ifelse(is.na(labels), pt$label, labels)
  if (nrow(weights) > 0) {
    # and put back where they were, with the variances and covariances of the
    # indicators. That of a composite without causes was not in the syntax.
    pt$user[pt$op == "~~" & pt$lhs == pt$rhs & pt$lhs %in% weights$lhs] <- 0
    pt <- dplyr::bind_rows(pt, weights, of_parts)
    pt <- pt[order(match(key(pt), before)), , drop = FALSE]
  }
  if (nrow(intercepts) > 0) {
    pt <- dplyr::bind_rows(pt, intercepts)
  }
  pt$est <- pt$ustart
  pt$std.all <- pt$ustart
  pt
}

#' Variables of a parameter table, in the order they first appear
#' @keywords internal
#' @noRd
path_variables <- function(pt) {
  v <- as.vector(t(as.matrix(pt[, c("lhs", "rhs")])))
  unique(v[nzchar(v)])
}

#' The latent variable each indicator loads on most
#'
#' Uses the absolute standardized loading (`std.all`), or `est` if there is
#' no standardized one; without estimates, the first latent variable in the
#' syntax. `NA` for variables that are not indicators.
#' @keywords internal
#' @noRd
path_primary_parents <- function(pt, vars) {
  ld <- pt[pt$op %in% path_indicator_ops, , drop = FALSE]
  size <- if ("loading_size" %in% names(ld)) {
    # (a model with several groups)
    ld$loading_size
  } else if ("std.all" %in% names(ld)) {
    abs(ld$std.all)
  } else if ("est" %in% names(ld)) {
    abs(ld$est)
  } else {
    rep(0, nrow(ld))
  }
  size[is.na(size)] <- 0
  vapply(stats::setNames(vars, vars), \(v) {
    rows <- which(ld$rhs == v)
    if (length(rows) == 0) {
      return(NA_character_)
    }
    # the largest loading; ties go to the first in the syntax
    ld$lhs[rows[which.max(size[rows])]]
  }, character(1))
}

#' Spread positions so neighbors are at least `spacing` apart, keeping their
#' order and their mean. `spacing` is one distance, or one for each pair of
#' neighbors, in order.
#' @keywords internal
#' @noRd
path_spread <- function(wanted, spacing) {
  o <- order(wanted)
  w <- wanted[o]
  placed <- w
  spacing <- rep_len(spacing, max(length(w) - 1, 1))
  for (i in seq_along(placed)[-1]) {
    placed[i] <- max(placed[i], placed[i - 1] + spacing[i - 1])
  }
  placed <- placed - mean(placed) + mean(w)
  out <- wanted
  out[o] <- placed
  out
}

#' Sizes used to estimate how much room path labels need
#'
#' The layout is made before the diagram is drawn, so the size of text in
#' diagram units is not known. A diagram is drawn to fit its figure, so the
#' wider it is, the larger its text is in diagram units. The text size (an
#' em) is taken to be `path_label_share` of the diagram's width (its larger
#' side, laid out without regard to labels), and at least `diagram_label_em`
#' units: 11 points in a figure 7 inches wide, or 16 points in one 10
#' inches wide, is about 1/45.
#' Half-sizes of nodes are those of [ob_observed()] and [ob_latent()].
#' @keywords internal
#' @noRd
path_label_share <- 1 / 45
path_label_margin <- 0.1
path_observed_half <- 1
# the least gap between the nodes of neighboring variables, when `node_sep` (or
# `layer_sep`) is not given
path_min_sep <- 0.2
# the most that a wide row of indicators moves away from its latent variables,
# between centers. Farther, the labels of 12 loadings run together
path_most_layer_gap <- 10
# the default of `error_sep` in ob_path_diagram()
path_default_error_sep <- 0.75
# the radius of the default error node, ob_error()
path_error_radius <- 0.5
path_latent_half <- sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)

#' The distances between layers that leave room on loadings for their labels
#'
#' Text and arrowheads have the same size on the page in any diagram, so the
#' wider a row of indicators is, the longer its loadings have to be, in the units
#' of the layout, to have room for a label and an arrowhead. The nearer the
#' labels are to the indicators, the less of each loading is beyond them.
#' @param pt,lay,sizes as in `path_layer_gaps()`
#' @param text the labels of the parameters in `pt`
#' @param em the size of the text, in the units of the layout
#' @param position where the labels are along the loadings, from the latent
#'   variables (0) to the indicators (1)
#' @returns the least distance between the centers of each layer and the next.
#'   Only that of the observed indicators and their latent variables can be over
#'   0, as the layers after it have few variables.
#' @keywords internal
#' @noRd
path_label_gaps <- function(pt, lay, sizes, text, em, position) {
  ranks <- sort(unique(lay$rank))
  out <- numeric(length(ranks) - 1)
  i <- match(pt$rhs, lay$id)
  j <- match(pt$lhs, lay$id)
  use <- which(pt$op %in% path_indicator_ops & lay$type[i] == "observed" & lay$rank[j] == lay$rank[i] + 1)
  # (the default distance is enough in a diagram that does not shrink)
  if (length(use) == 0 || em <= diagram_label_em) {
    return(out)
  }
  rows <- path_direction(lay) %in% c("up", "down")
  along <- \(z) if (rows) z$height else z$width
  label <- max(along(label_size_estimate(text[use], em = em)))
  half <- \(k) max(along(sizes)[match(lay$id[k], sizes$id)]) / 2
  beyond <- label / 2 + path_loading_clear * em
  r <- match(lay$rank[i[use[1]]], ranks)
  out[r] <- half(i[use]) + half(j[use]) + beyond / (1 - position)
  out
}

# the room for an arrowhead, some of the line before it, and the gap after it,
# relative to the size of the text
path_loading_clear <- 1.85

#' The distances between layers that keep loadings off the corners of indicators
#'
#' The loadings of a wide row of indicators arrive so flat that they meet the
#' corners of their boxes, with their arrowheads on the next box (PATH-11 and
#' DRAW-14 in `dev/PRINCIPLES.md`). A line toward the center of a square meets
#' the side that faces the latent variable if it rises at least as far as it
#' reaches along the row. Loadings that are spread around the middle of the
#' side (`path_loading_end()`) do not need this, nor do those on latent
#' variables, which have no corners.
#' @param pt a parameter table
#' @param lay a layout from `path_layout()`
#' @param sizes the sizes of the nodes, as in `path_layout()`
#' @returns the least distance between the centers of each layer and the next,
#'   at most `path_most_layer_gap`, or `NULL` if there are no such loadings
#' @keywords internal
#' @noRd
path_layer_gaps <- function(pt, lay, sizes) {
  k <- pt$op %in% path_indicator_ops
  f <- pt$lhs[k]
  v <- pt$rhs[k]
  shared <- v %in% v[duplicated(v)]
  general <- !(f %in% f[!shared])
  centered <- !shared | v %in% v[general]
  i <- match(v, lay$id)
  j <- match(f, lay$id)
  ranks <- sort(unique(lay$rank))
  from <- match(lay$rank[i], ranks)
  to <- match(lay$rank[j], ranks)
  # (the general factor of a bifactor model is before its indicators)
  use <- centered & lay$type[i] == "observed" & abs(to - from) == 1
  from <- pmin(from, to)
  if (!any(use)) {
    return(NULL)
  }
  i <- i[use]
  j <- j[use]
  rows <- path_direction(lay) %in% c("up", "down")
  reach <- if (rows) abs(lay$x[i] - lay$x[j]) else abs(lay$y[i] - lay$y[j])
  # a wide box in a row has a longer side to meet
  box <- match(lay$id[i], sizes$id)
  slope <- if (rows) sizes$height[box] / sizes$width[box] else sizes$width[box] / sizes$height[box]
  slope[is.na(slope)] <- 1
  need <- pmin(reach * pmin(slope, 1), path_most_layer_gap)
  out <- numeric(length(ranks) - 1)
  for (r in unique(from[use])) {
    out[r] <- max(need[from[use] == r])
  }
  out
}
