# Layout ----

#' Positions of the variables of a lavaan model in a path diagram
#'
#' Variables are placed in layers (ranks). In a model with latent variables,
#' the layers follow the measurement model: indicators form the first layer,
#' each latent variable is one layer beyond its indicators, and observed
#' variables that are not indicators join the first-order latent variables.
#' Regressions do not add layers; they order each layer, predictors before
#' outcomes (by the longest path), so a structural model reads along a row.
#' In a model without latent variables, variables with no predictors form
#' the first layer, and each outcome is one layer beyond its latest
#' predictor.
#'
#' Within the first layer, each latent variable's indicators are kept
#' together, in the order of their latent variables. Each later variable is
#' centered over its anchors: a latent variable over its primary indicators
#' (those that load most on it), other variables over their placed
#' predictors, or else beside their neighbors in the layer. Variables that
#' would overlap are spread apart.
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
#'   `path_text_size()`), and optionally their `position` along the visible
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
#' @returns a tibble with one row per variable: `id` (name), `type`
#'   (`"observed"` or `"latent"`), `rank` (layer, from 1), `order` (place in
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
  layer_sep = NULL
) {
  call <- rlang::current_env()
  pt <- path_partable(model, call = call)

  latents <- unique(pt$lhs[pt$op == "=~"])
  vars <- path_variables(pt)
  type <- ifelse(vars %in% latents, "latent", "observed")

  loadings <- data.frame(
    from = pt$rhs[pt$op == "=~"],
    to = pt$lhs[pt$op == "=~"]
  )
  regressions <- data.frame(
    from = pt$rhs[pt$op == "~"],
    to = pt$lhs[pt$op == "~"]
  )
  edges <- rbind(loadings, regressions)
  # structural order: predictors before outcomes. The variables of a
  # feedback loop are together (see path_loops.R).
  sr <- path_ranks(vars, regressions, call = call)
  loop <- path_loops(vars, regressions)
  if (length(latents) > 0) {
    rnk <- path_ranks(vars, loadings, loops = FALSE, call = call)
    indicators <- unique(loadings$from)
    rnk[!(vars %in% c(latents, indicators))] <- 2L
  } else {
    rnk <- sr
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
  in_order <- vars[order(sr, loop, seq_along(vars))]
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
  # neighbors joined by a path of a feedback loop are as far apart as layers
  # are, so that there is room for the path and its label
  loop_gap <- function(layer, gaps) {
    for (i in seq_along(gaps)) {
      pair <- layer[i + 0:1]
      if (loop[[pair[1]]] == loop[[pair[2]]] &&
        any(regressions$from %in% pair & regressions$to %in% pair)) {
        half <- along[pair] / 2
        missing <- is.na(half)
        half[missing] <- (default_half[match(pair, vars)])[missing]
        gaps[i] <- max(gaps[i], sum(half) + (layer_sep %||% path_default_layer_sep))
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
  rank_pos <- stats::setNames(cumsum(c(0, rank_gap)), ranks)
  pos_of <- \(v) rank_pos[[as.character(rnk[[v]])]]

  primary <- path_primary_parents(pt, vars)
  anchors <- lapply(stats::setNames(vars, vars), \(v) {
    if (v %in% latents) {
      a <- names(primary)[!is.na(primary) & primary == v]
      if (length(a) > 0) {
        return(a)
      }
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
  # the spacing of a layer before labels: fitted to its nodes, with room
  # for intercepts beside variances, and `extra` for the variances of a
  # middle layer
  base_spacing <- function(layer, s, extra = 0) {
    fitted <- fit_layer(layer, s) + extra
    if (!any(layer %in% roomy)) {
      return(fitted)
    }
    if (is.null(node_sep)) max(fitted, roomy_spacing) else fitted + (roomy_spacing - node_spacing)
  }
  u[first] <- cumsum(c(0, loop_gap(first, label_gap(first, base_spacing(first, node_spacing)))))
  last_rank <- max(rnk)
  for (r in sort(unique(rnk[rnk > 1]))) {
    layer <- vars[rnk == r]
    layer <- layer[order(reading[layer])]
    wanted <- vapply(layer, \(v) {
      a <- anchors[[v]]
      a <- a[!is.na(u[a])]
      if (length(a) == 0) NA_real_ else mean(u[a])
    }, numeric(1))
    # variables with no placed anchors go beside their neighbors in reading
    # order
    step <- fit_layer(layer, node_spacing)
    if (all(is.na(wanted))) {
      wanted <- (seq_along(wanted) - 1) * step
    }
    for (i in seq_along(wanted)[-1]) {
      if (is.na(wanted[i]) && !is.na(wanted[i - 1])) {
        wanted[i] <- wanted[i - 1] + step
      }
    }
    for (i in rev(seq_along(wanted))[-1]) {
      if (is.na(wanted[i]) && !is.na(wanted[i + 1])) {
        wanted[i] <- wanted[i + 1] - step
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
    gaps <- loop_gap(layer[o], label_gap(layer[o], base_spacing(layer, node_spacing, extra)))
    u[layer] <- path_spread(wanted, gaps)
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
    attr(lay, "arced") <- path_arced(lay, regressions)
  }
  lay
}

#' The parameter table a path diagram is drawn from
#'
#' Keeps loadings, regressions, and (co)variances, and stops for what the
#' first version cannot draw: several groups or levels, and composites.
#' @keywords internal
#' @noRd
path_partable <- function(model, call = rlang::caller_env()) {
  pt <- if (is.character(model)) {
    path_syntax_partable(model, call = call)
  } else {
    as.data.frame(as_partable(model, arg = "model", call = call))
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
  if (any(pt$op == "<~")) {
    cli::cli_abort(
      "Path diagrams of models with composites ({.code <~}) are not supported yet.",
      call = call
    )
  }
  intercepts <- pt[pt$op == "~1", , drop = FALSE]
  pt <- pt[pt$op %in% c("=~", "~", "~~"), , drop = FALSE]
  # intercepts are kept apart, so that they do not enter the layout
  attr(pt, "intercepts") <- intercepts
  attr(pt, "shared") <- NULL
  if (nrow(pt) == 0) {
    cli::cli_abort(
      "{.arg model} has no loadings ({.code =~}), regressions ({.code ~}), or covariances ({.code ~~}) to draw.",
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
path_syntax_partable <- function(model, call = rlang::caller_env()) {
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
  structural <- pt$op %in% c("=~", "~") | (pt$op == "~~" & pt$lhs != pt$rhs)
  # intercepts written in the syntax (e.g., `y ~ 2*1`) show their values,
  # but do not decide whether the model is standardized
  written <- pt$op == "~1" & pt$user == 1
  values <- pt$ustart[structural]
  if (length(values) == 0 || all(is.na(values))) {
    return(pt)
  }
  standardized <- !anyNA(values) && all(abs(values) <= 1)
  if (!standardized) {
    pt$est <- ifelse(structural | written, pt$ustart, NA_real_)
    attr(pt, "fixed_coefficients") <- TRUE
    return(pt)
  }
  # syntax that sets its own variances is already complete
  own_variances <- pt$op == "~~" & pt$lhs == pt$rhs & pt$user == 1 &
    !is.na(pt$ustart)
  if (any(own_variances)) {
    pt$est <- pt$ustart
    pt$std.all <- pt$ustart
    return(pt)
  }
  # simstandard completes models without intercepts, so the syntax is
  # written again without them, and they are added back after
  intercepts <- pt[written, , drop = FALSE]
  if (any(pt$op == "~1")) {
    kept <- pt$user == 1 & pt$op != "~1"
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
  pt <- parse_syntax(completed)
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

#' Layer of each variable: 1 for variables with no incoming edges,
#' otherwise one more than the highest layer among them (the longest path).
#' The variables of a feedback loop share a layer, one past whatever outside
#' the loop comes before any of them.
#' @param loops whether loops are allowed, or an error
#' @keywords internal
#' @noRd
path_ranks <- function(vars, edges, loops = TRUE, call = rlang::caller_env()) {
  loop <- path_loops(vars, edges)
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

#' The latent variable each indicator loads on most
#'
#' Uses the absolute standardized loading (`std.all`), or `est` if there is
#' no standardized one; without estimates, the first latent variable in the
#' syntax. `NA` for variables that are not indicators.
#' @keywords internal
#' @noRd
path_primary_parents <- function(pt, vars) {
  ld <- pt[pt$op == "=~", , drop = FALSE]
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
#' side, laid out without regard to labels), and at least `path_label_em`
#' units: 11 points in a figure 7 inches wide, or 16 points in one 10
#' inches wide, is about 1/45.
#' Half-sizes of nodes are those of [ob_observed()] and [ob_latent()].
#' @keywords internal
#' @noRd
path_label_em <- 0.45
path_label_share <- 1 / 45
path_label_margin <- 0.1
path_observed_half <- 1
# the least gap between the nodes of neighboring variables, when `node_sep` (or
# `layer_sep`) is not given
path_min_sep <- 0.2
# the defaults of `node_sep` and `layer_sep` in ob_path_diagram(), for `NULL`
path_default_node_sep <- 0.4
path_default_layer_sep <- 2.55
# the default of `error_sep` in ob_path_diagram()
path_default_error_sep <- 0.75
# the radius of the default error node, ob_error()
path_error_radius <- 0.5
path_latent_half <- sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)

#' Estimated width and height of label text, in diagram units, for text
#' whose size (an em) is `em` units
#'
#' Widths of characters are those of Helvetica (Arial), in ems; tags are
#' dropped. Height is one line. Both include half the padding of the
#' label.
#' @keywords internal
#' @noRd
path_text_size <- function(x, em = path_label_em) {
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
