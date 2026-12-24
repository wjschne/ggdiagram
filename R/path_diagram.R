# Path diagrams from lavaan models ----
#
# Design: dev/lavaan-design.md. `path_layout()` places the variables of a
# model; `ob_path_diagram()` builds the objects from it.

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

# ob_path_diagram class ----

# The parts of a diagram, in the order they are drawn
path_diagram_part_names <- c(
  "covariances",
  "variances",
  "paths",
  "errors",
  "intercepts",
  "observed",
  "latent",
  "error_labels",
  "corner_labels"
)

# Setting the observed or latent nodes (e.g., with `place()`, or
# `dg@observed["x1"]@center <- ...`) redraws what is attached to any node
# that moved
path_node_setter <- function(part) {
  force(part)
  function(self, value) {
    old <- S7::prop(self, part)
    S7::prop(self, part) <- value
    if (is.null(old) || is.null(value)) {
      return(self)
    }
    if (length(S7::prop(self, "groups")) > 0) {
      self <- path_pass_on(self, part, old, value)
    }
    lay <- S7::prop(self, "layout")
    if (nrow(lay) == 0) {
      return(self)
    }
    k <- match(value@id, lay$id)
    moved <- value@id[
      !is.na(k) &
        (abs(value@center@x - lay$x[k]) > 1e-9 |
          abs(value@center@y - lay$y[k]) > 1e-9)
    ]
    # all the nodes that moved are redrawn together, once
    if (length(moved) > 0) {
      self <- path_after_move(self, moved)
    }
    self
  }
}


# Setting any other part (e.g., `dg@paths@color <- "gray40"`) in a diagram
# with several groups changes it in each group
path_part_setter <- function(part) {
  force(part)
  function(self, value) {
    old <- S7::prop(self, part)
    S7::prop(self, part) <- value
    if (!is.null(old) && !is.null(value) && length(S7::prop(self, "groups")) > 0) {
      self <- path_pass_on(self, part, old, value)
    }
    self
  }
}

#' Each variable's name, type, and role in the model
#' @keywords internal
#' @noRd
path_variable_roles <- function(x) {
  lay <- x@layout
  pt <- x@data
  latents <- unique(pt$lhs[pt$op == "=~"])
  indicators <- unique(pt$rhs[pt$op == "=~"])
  outcomes <- unique(pt$lhs[pt$op == "~"])
  # (a moderator predicts, even without a path of its own)
  moderators <- lapply(x@recipes, \(r) if (r$role == "moderation") r$vars[1])
  predictors <- unique(c(pt$rhs[pt$op == "~"], unlist(moderators)))
  role <- ifelse(
    lay$id %in% latents,
    "factor",
    ifelse(
      lay$id %in% indicators,
      "indicator",
      ifelse(
        lay$id %in% outcomes,
        "outcome",
        ifelse(lay$id %in% predictors, "predictor", "other")
      )
    )
  )
  # in a multilevel model
  role[lay$type == "latent" & role != "factor"] <- "coefficient"
  role[lay$type == "intercept"] <- "intercept"
  tibble::tibble(id = lay$id, type = lay$type, role = role)
}

# ob_path_diagram ----

#' Path diagrams from lavaan and lme4 models
#'
#' Makes a path diagram of a lavaan model, or of a multilevel model fitted
#' with [lme4::lmer()], as ordinary ggdiagram objects:
#' nodes for the observed and latent variables, paths for loadings and
#' regressions, and variances and covariances, labeled with the estimates.
#' Add it to a plot with `ggdiagram() + ob_path_diagram(fit)`. Its parts
#' are ordinary ggdiagram objects, so they can be read and changed with `@`
#' (e.g., `dg@paths@color <- "gray40"`, or `dg@latent["speed"]@fill <-
#' "firebrick"`). Moving a node (e.g., with [place()], or by setting its
#' `@center`) redraws the paths, variances, covariances, error node, and
#' intercept attached to it. To change parts by their place in the model,
#' use [restyle()], [omit()], and [align_labels()].
#'
#' The variables are placed in layers. In a model with latent variables,
#' indicators form the first layer, each latent variable is one layer beyond
#' its indicators, and the regressions among the latent variables order
#' their row, predictors before outcomes, as in most published SEM figures.
#' A regression or covariance between variables that are not neighbors in
#' their row curves over the ones in between. In a model without latent
#' variables, the layers run from the variables with no predictors to the
#' last outcome. Each latent variable is centered over the indicators that
#' load on it most, and each indicator group stays together.
#'
#' In a model with feedback loops (a nonrecursive model, such as `y1 ~ y2`
#' with `y2 ~ y1`), the variables of a loop share a layer. Two paths between
#' the same two variables are drawn side by side.
#'
#' Intercepts (`~1`) are drawn as triangles labeled `1`, each with a path to
#' its variable, beside the variable's variance (see `intercepts`).
#'
#' Lavaan models with several levels or composites (`<~`) are not supported
#' yet. Thresholds (`|`) and defined parameters (`:=`) are not drawn.
#'
#' @section Moderators:
#' lavaan has only the product of two variables (e.g., `y ~ x + w + x:w`), but
#' a diagram of moderation has an arrow from the moderator to the path that
#' it changes. Such a product is drawn that way: the second variable of the
#' product (here, `w`) points at the path from the first one (`x`) to the
#' outcome, and the arrow has the label the product's path would have. To
#' make `x` the moderator, write `w:x`, or use `moderators = "x"`.
#'
#' Moderators that nothing predicts go outside the other paths, on the side
#' where their arrows cross the fewest. Their variances, covariances, and
#' intercepts, and those of the products, are left out of the diagram, but
#' they are still in `@data`. With `moderators = FALSE`, the products are
#' observed variables, and nothing is left out. (In `@layout`, these
#' moderators have no `rank` or `order`.)
#'
#' The arrow has the id of the product's path (e.g., `"y ~ x:w"`). It
#' follows its path when variables are moved, and
#' `restyle(dg, "y ~ x:w", to_position = 0.5)` sets where along the path it
#' ends. Removing the moderator's own path (e.g., `omit(dg, "y ~ w")`) makes
#' a conceptual diagram.
#'
#' A product stays an ordinary variable if it has three or more variables,
#' if its first variable does not predict the same outcomes, or if it does
#' anything else in the model than predict. So does a product computed in the
#' data (e.g., a column `xw`).
#'
#' @section Several groups:
#' A model fitted to several groups (e.g., `lavaan::cfa(model, data, group =
#' "school")`) has a diagram for each group, all with the same layout, in
#' facets. The variable of the facets is `.group`, so
#' `+ ggplot2::facet_wrap(~.group, nrow = 1)` arranges them otherwise.
#' With `groups = "combined"`, one diagram has the estimates of all the
#' groups on each path (e.g., `.45 / .62`), or one number where they are the
#' same. A dash stands for a group without the parameter.
#'
#' [restyle()], [omit()], [place()], and the other functions that change a
#' diagram change it in every group. `restyle()`, [restyle_each()], and
#' `omit()` take the names of groups in `group` to change only those (e.g.,
#' `restyle(dg, "x4", fill = "gold", group = "Pasteur")`). The diagram of one
#' group is `dg@groups[["Pasteur"]]`. The other properties of the diagram,
#' such as `@paths`, show the first group, and a style set in them with `@`
#' is set in every group.
#'
#' The keyword `"equal"` chooses the parameters held equal across the groups,
#' `"fixed"` those fixed to the same value in all of them, and `"free"` the
#' others (e.g., `restyle(dg, "free", color = "firebrick")`). `"equal
#' labels"`, `"fixed labels"`, and `"free labels"` choose their labels.
#' Parameters held equal are equal only before they are standardized, so use
#' `estimates = "est"` to show that they are.
#'
#' @section Multilevel models:
#' A model fitted with [lme4::lmer()] is drawn in the style of Curran and
#' Bauer (2007). The level-1 predictors are on the left, the outcome is on
#' the right, and the level-2 predictors (those with one value in each group)
#' are on top. The triangles `1_1` and `1_2` are the intercepts of the two
#' levels. Each intercept or slope that varies among groups, or depends on a
#' level-2 predictor, is a circle on its path, with its random effect as an
#' error node. An interaction of predictors from different levels (e.g.,
#' `x:w`) is a path from the level-2 predictor to the slope of the other
#' one (`"b_x ~ w"`).
#'
#' For example:
#'
#' ```r
#' fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
#' ggdiagram() + ob_path_diagram(fit, estimates = "symbols")
#' ```
#'
#' Coefficients have ids such as `"b_x"` and `"b_intercept"`. They are the
#' `latent` nodes, and stay on their paths when other variables move. One
#' that is moved itself stays where it is put.
#'
#' For these models, `estimates` is `"est"` (the default), `"symbols"`
#' (Greek letters, such as the \eqn{\gamma_{01}} of a path), or `"none"`,
#' and `residuals` is `"error"` (the default) or `"none"`. Variances and
#' covariances are shown, not standard deviations and correlations.
#' `node_sep` is the distance between the rows of level-1 predictors, and
#' `layer_sep` the distance from them to the outcome. The diagram always
#' runs to the right with its intercepts, and has no significance stars.
#' Models with more than one grouping variable, or more than one set of
#' random effects (e.g., `(x || group)`), are not supported yet.
#' @references Curran, P. J., & Bauer, D. J. (2007). Building path diagrams
#'   for multilevel models. *Psychological Methods*, *12*(3), 283--297.
#'   \doi{10.1037/1082-989X.12.3.283}
#' @param model a lavaan fit object, lavaan model syntax, a lavaan
#'   parameter table, or a multilevel model fitted with [lme4::lmer()] (see
#'   the section below). Estimates are shown only when it has them: a fit, a
#'   table with estimate columns, or syntax with coefficients. Syntax whose
#'   loadings, regressions, and covariances all have coefficients from -1 to
#'   1 (e.g., `"F =~ .7*x1 + .8*x2"`) is taken as a standardized model and
#'   completed with [simstandard::model_complete()], which adds the
#'   residual variances, unless the syntax sets variances itself; other
#'   coefficients in syntax are shown as given.
#' @param direction direction from the first layer to the last: `"up"`,
#'   `"right"`, `"down"`, or `"left"`. The default is `"up"` for models with
#'   latent variables and `"right"` for models without them.
#' @param estimates which estimates label the paths, variances, and
#'   covariances: `"std.all"` (standardized), `"est"` (unstandardized),
#'   `"std.lv"` (latent variables standardized), or `"none"` (or `FALSE`).
#'   The default is `"std.all"` when `model` has estimates and `"none"` when
#'   it does not.
#'   Where no number is shown, a parameter named in the model syntax (e.g.,
#'   `a` in `y ~ a*x`) is labeled with its name. Unstandardized estimates
#'   have two decimals (`0.78`), but a parameter fixed in the model shows
#'   the value it was fixed to, as it would be written (`1`, `0.5`), so that
#'   set and estimated values can be told apart (e.g., the loadings of a
#'   growth model, or a marker loading fixed at 1).
#' @param residuals how residual variances are drawn: `"variance"` (a
#'   double-headed arrow on the variable), `"error"` (an error node with a
#'   path to each variable that has predictors or is an indicator, labeled
#'   with the residual variance just beyond it), `"arrow"` (a short arrow
#'   from the residual variance), or `"none"` (or `FALSE`). With these,
#'   variables with no predictors get variance arrows unless `residuals =
#'   "none"`. Or a notation: `"ram"`, `"lisrel"`, or `"amos"`. The names,
#'   numbers, and other details of a style are set with [residual_style()].
#' @param intercepts which intercepts (`~1`) are drawn: `NULL` (the default)
#'   draws those written in the model syntax (e.g., `i ~ 1` in a growth
#'   model), not those lavaan adds (e.g., with `meanstructure = TRUE`);
#'   `TRUE` draws all of them, and `FALSE` none.
#' @param signif if `TRUE`, stars mark estimates by their p-values (`*`
#'   below .05, `**` below .01, `***` below .001).
#' @param labels node labels: a named character vector (e.g.,
#'   `c(x1 = "Visual<br>Perception")`), in which variables not named keep
#'   their names, or a function (or a formula, as in [rlang::as_function()])
#'   that is given the names of all variables, observed and latent, and
#'   returns their labels (e.g., `\(x) gsub("_", " ", x)` or `~ toupper(.x)`).
#'   A function returning `NA` for a variable keeps its name. Labels can use
#'   markdown, as in [ob_label()].
#' @param path_labels `NULL`, or a function (or a formula) that is given
#'   the text of the labels of all paths, variances, covariances,
#'   intercepts, and error nodes, as they would be shown (estimates such as
#'   `".85"`, or the names of parameters such as `"gamma_1"`), and returns
#'   their text (e.g., `path_labels = replace_greek_text`). It is applied
#'   before the layout makes room for the labels, and the text is kept when
#'   the diagram is redrawn (e.g., by [place()]). A function returning `NA`
#'   for a label keeps its text.
#' @param align_loadings if `TRUE` (the default), the labels of loadings
#'   are lined up with [align_labels()], so that those between the same two
#'   layers sit at the same height (or the same `x` when the layers run side
#'   by side). Use `FALSE`, or later `align_labels(dg, "loadings", position
#'   = NULL)`, to leave each label at the middle of its path. Aligned labels
#'   that would crowd their neighbors (e.g., `estimates = "est"` with
#'   `signif = TRUE`) are moved toward the indicators, up to 70% of the
#'   way, where the paths are further apart. How much room labels need is
#'   estimated for text at about 11 points in a figure 7 inches wide; in a
#'   large model, labels can still crowd. Then use a wider figure, a
#'   smaller `font_size` in [ggdiagram()], or [align_labels()].
#' @param observed,latent,error functions that make the nodes, called with
#'   `center`, `label`, and `id`. Use [redefault()] to style them (e.g.,
#'   `latent = redefault(ob_latent, fill = "gray90")`).
#' @param intercept function that makes the triangles of intercepts, called
#'   with `label` (`"1"`) and `id`, such as [ob_intercept()] or a
#'   [redefault()] of it (the default is white with a black border)
#' @param path function that makes loadings and regressions, called with
#'   `from`, `to`, `label`, and `id`, such as [connect()] or a [redefault()]
#'   of it
#' @param variance,covariance functions that make variances and
#'   covariances, such as [ob_variance()] and [ob_covariance()] or
#'   [redefault()]s of them (e.g., `covariance = redefault(ob_covariance,
#'   arc_bend = 0.4)` for covariances drawn as circular arcs). A covariance
#'   between variables with others between them is made loose enough to
#'   clear their variances at a `looseness` of 1, and the `looseness` of
#'   `covariance` (e.g., `redefault(ob_covariance, looseness = 0.4)`) makes
#'   it looser or tighter in proportion. To set one covariance exactly, use
#'   [restyle()].
#' @param node_sep,layer_sep the distance between the edges of neighboring nodes
#'   in a layer (`node_sep`, 0.4), and between neighboring layers at their
#'   tallest nodes (`layer_sep`, 2.55, or 3.4 in a model with moderators and
#'   no latent variables), as in [ob_array()]. Each layer is
#'   spaced by its widest node plus `node_sep`, so larger shapes from `observed`
#'   or `latent` keep the same gaps. A middle layer with three or more
#'   variables gets more room (1.75 with variances, 2.25 with error nodes),
#'   so that the variances of those between its ends fit between them, and
#'   a layer whose path labels would crowd (e.g., estimates with stars) gets
#'   up to half again as much; see `align_loadings`.
#' @param node_spacing,layer_spacing `NULL`, or distances between centers instead:
#'   of neighboring variables in a layer (`node_spacing`), and of neighboring
#'   layers (`layer_spacing`). Given, they replace `node_sep` (or `layer_sep`),
#'   which cannot be given with them; nodes too large for them are spread
#'   so that they are at least 0.2 apart. With the default nodes, `node_spacing
#'   = 2.4` and `layer_spacing = 5` give the default layout of a factor
#'   model.
#' @param error_sep,error_spacing with error nodes or short arrows, the
#'   distance between the edges of each error node and its variable
#'   (`error_sep`: 0.75 with `residuals = "error"`, and in the other styles
#'   1.1, or 1.6 with a number on the error's path), or, given instead,
#'   between their centers (`error_spacing`). One
#'   error node's side and distance are set with [restyle()] (e.g.,
#'   `restyle(dg, "e_x1", where = "left", sep = 1)`).
#' @param moderators whether products of two variables (e.g., `x:w` in
#'   `y ~ x + w + x:w`) are drawn as arrows from a moderator to a path:
#'   `TRUE` (the default; the second variable of each product is its
#'   moderator), `FALSE` (each product is an observed variable), or the
#'   names of variables that are moderators wherever they are in a product
#'   (e.g., `"x"`). See the section Moderators.
#' @param groups for a model with several groups: `"separate"` (the default)
#'   for a diagram of each group, in facets, or `"combined"` for one diagram
#'   with the estimates of every group. See the section Several groups.
#' @returns An `ob_path_diagram` object, whose parts are the properties
#'   below, each `NULL` if the model has none.
#' @prop observed An [`ob_ellipse`] of the observed variables, with their
#'   names as `id`, or `NULL`
#' @prop latent An [`ob_circle`] of the latent variables, with their names
#'   as `id`, or `NULL`
#' @prop errors An [`ob_circle`] of error nodes, with `id`s such as
#'   `"e_x1"`, or `NULL`. A short arrow (`residuals = "arrow"`) comes from an
#'   error node without a border, whose label is at the start of the arrow.
#' @prop error_labels An [`ob_label`] of the residual variances, beside the
#'   error nodes, or `NULL`
#' @prop corner_labels An [`ob_label`] of the numbers at the upper right
#'   corners of variables (see [residual_style()]), with the names of the
#'   variables as `id`, or `NULL`
#' @prop intercepts An [`ob_intercept`] of the triangles of intercepts, with
#'   `id`s such as `"1_x1"`, or `NULL`
#' @prop paths Loadings, regressions, and paths from moderators, error
#'   nodes, and intercepts, with `id`s in lavaan syntax (e.g., `"visual =~ x1"` or
#'   `"x1 ~1"`); an [`ob_shape_list`] if some are arcs
#' @prop variances Variances and residual variances, with `id`s such as
#'   `"x1 ~~ x1"`
#' @prop covariances Covariances, with `id`s such as `"visual ~~ textual"`
#' @prop layout A tibble with the position of each variable (`id`, `type`,
#'   `rank`, `order`, `x`, and `y`). Moved variables have no `rank` or
#'   `order`.
#' @prop data The lavaan parameter table the diagram was made from
#' @prop groups A list of the diagrams of the groups, by name, for a model
#'   with several groups; otherwise an empty list
#' @prop variables A tibble with each variable's name (`id`), `type`
#'   (`"observed"` or `"latent"`), and `role` (`"indicator"`,
#'   `"factor"`, `"outcome"`, `"predictor"`, or `"other"`). A multilevel
#'   model also has the type and role `"intercept"` and the role
#'   `"coefficient"`.
#' @prop shares The shares of each variable's variance, set by
#'   [show_variance()]; no rows without them
#' @prop recipes,makers,outward,direction,error_text,error_sep,error_spacing,error_where,alignments,share_fill,corner_text,residual_covariances
#'   Internal: how each connector is made, where each error node goes, and
#'   settings from [restyle()], [align_labels()], and [show_variance()]
#' @seealso [residual_style()] for the ways to draw residuals; [restyle()],
#'   [omit()], [align_labels()], [show_variance()],
#'   [place_path_diagram], [arrange_indicators()], and [path_selectors] to change a diagram;
#'   [ob_observed()], [ob_latent()], [ob_error()], and [ob_intercept()] for
#'   the nodes; and [get_depth()]
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' "
#' fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#' dg <- ob_path_diagram(fit)
#' dg
#' dg@latent
#' dg@variables
#'
#' # change a part with @
#' dg@paths@color <- "gray40"
#' dg@latent["visual"]@fill <- "gray90"
#' ggdiagram(font_size = 14) + dg
#'
#' # a model written as standardized syntax, in which w moderates the path
#' # from x to y
#' ob_path_diagram("y ~ .4*x + .3*w + .2*x:w")
ob_path_diagram <- S7::new_class(
  name = "ob_path_diagram",
  package = "ggdiagram",
  properties = list(
    observed = S7::new_property(
      S7::class_any,
      setter = path_node_setter("observed")
    ),
    latent = S7::new_property(
      S7::class_any,
      setter = path_node_setter("latent")
    ),
    errors = S7::new_property(S7::class_any, setter = path_part_setter("errors")),
    error_labels = S7::new_property(S7::class_any, setter = path_part_setter("error_labels")),
    corner_labels = S7::new_property(S7::class_any, setter = path_part_setter("corner_labels")),
    intercepts = S7::new_property(
      S7::class_any,
      setter = path_node_setter("intercepts")
    ),
    paths = S7::new_property(S7::class_any, setter = path_part_setter("paths")),
    variances = S7::new_property(S7::class_any, setter = path_part_setter("variances")),
    covariances = S7::new_property(S7::class_any, setter = path_part_setter("covariances")),
    groups = S7::class_list,
    layout = S7::class_data.frame,
    data = S7::class_data.frame,
    variables = S7::new_property(getter = function(self) {
      path_variable_roles(self)
    }),
    recipes = S7::class_list,
    makers = S7::class_list,
    outward = S7::class_list,
    direction = S7::class_character,
    error_text = S7::class_character,
    error_sep = S7::class_numeric,
    error_spacing = S7::class_numeric,
    error_where = S7::class_list,
    alignments = S7::class_list,
    shares = S7::class_data.frame,
    share_fill = S7::class_character,
    corner_text = S7::class_character,
    residual_covariances = S7::class_character
  ),
  constructor = function(
    model,
    direction = NULL,
    estimates = NULL,
    residuals = c("variance", "error", "arrow", "none", "ram", "lisrel", "amos"),
    intercepts = NULL,
    signif = FALSE,
    labels = NULL,
    path_labels = NULL,
    align_loadings = TRUE,
    observed = ob_observed,
    latent = ob_latent,
    error = ob_error,
    intercept = redefault(
      ob_intercept,
      fill = "white",
      color = "black",
      vertex_radius = grid::unit(2,units = "pt")),
    path = redefault(connect, resect = 2),
    variance = ob_variance,
    covariance = redefault(ob_covariance, looseness = 0.8),
    node_sep = 0.4,
    layer_sep = 2.55,
    node_spacing = NULL,
    layer_spacing = NULL,
    error_sep = 0.75,
    error_spacing = NULL,
    moderators = TRUE,
    groups = c("separate", "combined")
  ) {
    call <- rlang::current_env()
    groups <- rlang::arg_match(groups, error_call = call)
    # what the diagrams of a model's groups have in common, while each is made
    shared <- attr(model, "shared")
    if (is.null(shared)) {
      tables <- path_group_tables(model, call = call)
      if (!is.null(tables)) {
        given <- setdiff(names(formals()), c("model", "groups"))
        is_given <- vapply(given, \(a) !eval(call("missing", as.name(a)), call), logical(1))
        return(path_grouped_diagram(tables, mget(given[is_given], call), groups))
      }
    }
    is_multilevel <- inherits(model, "merMod")
    given_sep <- list(
      node = if (!missing(node_sep)) node_sep,
      layer = if (!missing(layer_sep)) layer_sep,
      error = if (!missing(error_sep)) error_sep
    )
    given_spacing <- list(node = node_spacing, layer = layer_spacing, error = error_spacing)
    for (arg in c("node_sep", "layer_sep", "node_spacing", "layer_spacing", "error_sep", "error_spacing")) {
      v <- get(arg)
      if (!is.null(v) && !(is.numeric(v) && length(v) == 1 && is.finite(v) && v >= 0)) {
        cli::cli_abort(
          "{.arg {arg}} must be {.code NULL} or a number of at least 0, not {.obj_type_friendly {v}}.",
          call = call
        )
      }
    }
    # distances between centers, given, replace those between edges; the
    # layout still takes a distance between centers for the room it adds
    # (e.g., for intercepts), here the one that `node_sep` gives default nodes
    if (!is.null(node_spacing)) {
      if (!missing(node_sep)) {
        cli::cli_abort(
          "Give {.arg node_sep} (between edges) or {.arg node_spacing} (between centers), not both.",
          call = call
        )
      }
      node_sep <- NULL
    } else {
      node_sep <- node_sep %||% path_default_node_sep
      node_spacing <- node_sep + 2 * path_observed_half
    }
    if (!is.null(layer_spacing)) {
      if (!missing(layer_sep)) {
        cli::cli_abort(
          "Give {.arg layer_sep} (between edges) or {.arg layer_spacing} (between centers), not both.",
          call = call
        )
      }
      layer_sep <- NULL
    } else {
      layer_sep <- layer_sep %||% path_default_layer_sep
      layer_spacing <- layer_sep + path_observed_half + path_latent_half
    }
    if (is_multilevel && missing(residuals)) {
      residuals <- "error"
    }
    style <- path_residual_style(residuals, call = call)
    # a short arrow is the path of an error node that is not drawn
    residuals <- if (style@draw == "arrow") "error" else style@draw
    path_text <- path_label_function(path_labels, call = call)
    if (is_multilevel) {
      unused <- c(
        direction = !is.null(direction) && !identical(direction, "right"),
        residuals = !(identical(style, residual_style("error")) || identical(style, residual_style("none"))),
        intercepts = isFALSE(intercepts),
        signif = isTRUE(signif),
        moderators = !isTRUE(moderators)
      )
      if (any(unused)) {
        bad <- names(unused)[unused]
        cli::cli_abort(
          c(
            "{.arg {bad}} cannot have {?this value/these values} for a multilevel model.",
            i = "The diagram runs to the {.val right}, with its intercepts, and its residuals are {.val error} nodes or {.val none}. {.pkg lme4} gives no p-values. Level-2 variables moderate the slopes of level-1 variables."
          ),
          call = call
        )
      }
      # the default nodes, in the sizes of these diagrams
      if (missing(latent)) {
        latent <- redefault(ob_latent, radius = 0.6)
      }
      if (missing(error)) {
        error <- redefault(ob_error, radius = 0.45)
      }
      if (missing(intercept)) {
        intercept <- redefault(intercept, width = 2)
      }
      m <- multilevel_diagram(
        model,
        estimates = estimates,
        residuals = residuals,
        labels = labels,
        path_text = path_text,
        observed = observed,
        latent = latent,
        error = error,
        intercept = intercept,
        row_sep = list(sep = given_sep$node, spacing = given_spacing$node),
        column_sep = list(sep = given_sep$layer, spacing = given_spacing$layer),
        error_sep = list(sep = given_sep$error, spacing = given_spacing$error),
        call = call
      )
      x <- S7::new_object(
        S7::S7_object(),
        observed = m$observed,
        latent = m$latent,
        errors = m$errors,
        error_labels = NULL,
        intercepts = m$intercepts,
        paths = NULL,
        variances = NULL,
        covariances = NULL,
        layout = m$layout,
        data = m$data,
        recipes = m$recipes,
        alignments = list(),
        makers = list(path = path, variance = variance, covariance = covariance),
        outward = m$outward,
        direction = "right",
        error_text = character(0),
        groups = list(),
        error_sep = m$error_sep,
        error_spacing = m$error_spacing,
        error_where = m$error_where,
        shares = data.frame(),
        share_fill = character(0),
        corner_text = character(0),
        residual_covariances = "errors"
      )
      return(multilevel_connect(x))
    }
    pt <- path_partable(model, call = call)
    est <- path_text(path_estimate_labels(pt, estimates, signif, call = call))
    # the text that the layout has room for
    room <- if (is.null(shared)) {
      est
    } else {
      path_shared_text(shared, \(d) path_text(path_estimate_labels(path_partable(d), estimates, signif, call = call)))
    }
    # Products drawn as moderator arrows are not variables of the diagram.
    # Moderators with no other place in the model go outside the paths, so
    # they are left out of the layout, and their variances and covariances
    # out of the diagram.
    mods <- path_moderations(pt, moderators, call = call)
    outside <- path_outside_moderators(pt, mods)
    mods$label <- est[mods$row]
    full <- pt
    gone <- pt$lhs %in% mods$product | pt$rhs %in% mods$product |
      (pt$op == "~~" & (pt$lhs %in% outside | pt$rhs %in% outside))
    if (any(gone)) {
      pt <- pt[!gone, , drop = FALSE]
      est <- est[!gone]
      room <- room[!gone]
    }
    # the paths of the moderators outside the layout
    is_main <- pt$op == "~" & pt$rhs %in% outside
    main <- pt[is_main, , drop = FALSE]
    main$label_text <- est[is_main]
    if (any(is_main)) {
      pt <- pt[!is_main, , drop = FALSE]
      est <- est[!is_main]
      room <- room[!is_main]
    }
    for (a in c("intercepts", "fixed_coefficients")) {
      attr(pt, a) <- attr(full, a)
    }
    if (nrow(mods) > 0 && is.null(given_sep$layer) && is.null(given_spacing$layer) && !any(pt$op == "=~")) {
      layer_sep <- path_moderator_layer_sep
      layer_spacing <- layer_sep + path_observed_half + path_latent_half
    }
    if (isTRUE(shared$combined) && is.null(given_sep$layer) && is.null(given_spacing$layer) && !any(pt$op == "=~")) {
      # paths that run along the text of their labels are longer by as much
      # as the numbers of several groups are wider than one
      wider <- max(0, path_text_size(room[pt$op == "~"])$width) - path_text_size(".00")$width
      layer_sep <- layer_sep + max(0, wider)
      layer_spacing <- layer_spacing + max(0, wider)
    }
    style <- path_settle_style(style, path_estimate_kind(pt, estimates))
    shows <- \(at) style@value != "none" && style@value_at %in% at
    if (missing(error) && style@draw == "arrow") {
      error <- redefault(ob_error, radius = 0.3, color = NA, fill = NA)
    }
    if (missing(error_sep) && is.null(error_spacing)) {
      # room for a short arrow, and for a label on it
      error_sep <- if (style@show_ones || shows("path")) {
        1.6
      } else if (style@draw == "arrow" || !identical(style@name, "none") || shows(c("inside", "loop"))) {
        1.1
      }
    }
    if (!is.null(error_spacing) && !missing(error_sep)) {
      cli::cli_abort(
        "Give {.arg error_sep} (between edges) or {.arg error_spacing} (between centers), not both.",
        call = call
      )
    }
    error_sep <- error_sep %||% path_default_error_sep
    # room beside a variable for its variance, or its error node and label
    # (with error_spacing, as far as it puts error nodes from default nodes)
    error_room <- if (is.null(error_spacing)) {
      error_sep
    } else {
      error_spacing - path_error_radius - path_observed_half
    }
    side_room <- switch(residuals, variance = 1.75, error = error_room + if (shows("loop")) 2.5 else 1.5, none = 0)
    # variables whose intercepts go beside their variances (or error nodes),
    # diagonally, need room for them between their neighbors
    ints <- path_chosen_intercepts(pt, path_variables(pt), intercepts, call = call)
    roomy <- if (residuals == "none") character(0) else ints$lhs
    roomy_spacing <- node_spacing + 1
    labels <- path_node_labels(
      labels,
      union(setdiff(path_variables(full), mods$product), outside),
      call = call
    )
    node_label <- function(ids) {
      out <- ids
      hit <- ids %in% names(labels)
      out[hit] <- labels[ids[hit]]
      unname(out)
    }
    # the sizes of the nodes, made once with their makers, so that the layout
    # keeps them from overlapping
    node_sizes <- path_node_sizes(pt, observed, latent, node_label)
    # laid out once without regard to labels, to estimate the size of text
    plain <- path_layout(
      pt,
      direction = direction,
      node_spacing = node_spacing,
      layer_spacing = layer_spacing,
      side_room = side_room,
      roomy = roomy,
      roomy_spacing = roomy_spacing,
      sizes = node_sizes,
      node_sep = node_sep,
      layer_sep = layer_sep
    )
    # aligned labels of loadings that would crowd move toward the indicators
    # (up to 70% of the way, short of the arrowheads), where their paths are
    # further apart; the layout is widened only for what is left, to at most
    # half again `node_spacing`. Widening helps less than it seems: a wider
    # diagram is drawn smaller to fit its figure, so its text is larger
    # relative to it. Where a layer's variables fill the figure's width, the
    # room between their labels depends on the figure, not the spacing, and
    # the largest models need a larger figure or smaller text.
    is_loading <- pt$op[pt$op %in% c("=~", "~")] == "=~"
    movable <- isTRUE(align_loadings) && any(is_loading)
    sizes <- path_label_sizes(pt, room, plain)
    loading_position <- 0.5
    repeat {
      sizes$position <- ifelse(is_loading, loading_position, 0.5)
      lay <- path_layout(
        pt,
        direction = direction,
        node_spacing = node_spacing,
        layer_spacing = layer_spacing,
        side_room = side_room,
        path_labels = sizes,
        max_spacing = 1.5 * max(node_spacing, if (length(roomy) > 0) roomy_spacing),
        roomy = roomy,
        roomy_spacing = roomy_spacing,
        sizes = node_sizes,
        node_sep = node_sep,
        layer_sep = layer_sep
      )
      if (!movable || !isTRUE(attr(lay, "widened")) || loading_position >= 0.7) {
        break
      }
      loading_position <- round(loading_position + 0.05, 2)
    }
    direction <- path_direction(lay)
    outward <- path_outward(lay, direction)
    for (a in c("widened", "direction", "arced")) {
      attr(lay, a) <- NULL
    }

    make_nodes <- function(fn, type) {
      # (moderators outside the layout are placed later)
      extra <- if (type == "observed") outside
      d <- lay[lay$type == type, ]
      if (nrow(d) + length(extra) == 0) {
        return(NULL)
      }
      ids <- c(d$id, extra)
      none <- rep(0, length(extra))
      fn(
        center = ob_point(c(d$x, none), c(d$y, none)),
        label = node_label(ids),
        id = ids
      )
    }
    obs_nodes <- make_nodes(observed, "observed")
    lat_nodes <- make_nodes(latent, "latent")
    # connectors are made from style-free copies of the nodes, so that node
    # styles (e.g., `color = NA` for no border) do not pass to the arrows
    node <- function(v) {
      path_bare(
        if (lay$type[match(v, lay$id)] == "latent") lat_nodes[v] else obs_nodes[v]
      )
    }

    # residual variances: on the variable, or on an error node
    is_self <- pt$op == "~~" & pt$lhs == pt$rhs
    self <- pt[is_self, , drop = FALSE]
    self_est <- est[is_self]
    is_edge <- pt$op %in% c("=~", "~")
    edges <- pt[is_edge, , drop = FALSE]
    edge_to <- ifelse(edges$op == "=~", edges$rhs, edges$lhs)
    endogenous <- self$lhs %in% edge_to
    has_residual <- residuals != "none" & endogenous &
      (!style@outcomes_only | self$lhs %in% pt$lhs[pt$op == "~"])
    has_error <- residuals == "error" & has_residual
    # the names and numbers of the residuals
    value <- path_residual_values(self, self_est, style@value, path_text, call = call)
    value[!endogenous] <- ""
    if (residuals != "none") {
      value[!has_residual] <- ""
    }
    corner_text <- rep("", nrow(self))
    if (shows("corner")) {
      corner_text <- value
    }
    if (style@exogenous == "corner") {
      corner_text[!endogenous] <- self_est[!endogenous]
    }
    corner_text <- stats::setNames(corner_text, self$lhs)
    err_nodes <- NULL
    if (any(has_error)) {
      # numbered in the order of the diagram
      with_error <- lay$id[lay$id %in% self$lhs[has_error]]
      inside <- if (shows("inside")) {
        value[match(with_error, self$lhs)]
      } else {
        path_residual_names(with_error, pt, style@name, call = call)
      }
      names(inside) <- with_error
      err_nodes <- path_bind(purrr::map(self$lhs[has_error], \(v) {
        text <- inside[[v]]
        path_put_error(
          if (nzchar(text)) {
            error(id = paste0("e_", v), label = text)
          } else {
            error(id = paste0("e_", v))
          },
          from = node(v),
          where = outward[[v]],
          sep = error_sep,
          spacing = error_spacing
        )
      }))
    }

    x <- S7::new_object(
      S7::S7_object(),
      observed = obs_nodes,
      latent = lat_nodes,
      errors = err_nodes,
      error_labels = NULL,
      paths = NULL,
      variances = NULL,
      covariances = NULL,
      layout = lay,
      data = full,
      recipes = list(),
      groups = list(),
      alignments = list(),
      makers = list(path = path, variance = variance, covariance = covariance),
      outward = outward,
      direction = direction,
      error_text = stats::setNames(
        if (shows("beside")) value[has_error] else rep("", sum(has_error)),
        self$lhs[has_error]
      ),
      error_sep = stats::setNames(rep(error_sep, sum(has_error)), self$lhs[has_error]),
      error_spacing = stats::setNames(
        rep(error_spacing %||% NA_real_, sum(has_error)),
        self$lhs[has_error]
      ),
      error_where = list(),
      shares = data.frame(),
      share_fill = character(0),
      corner_text = corner_text,
      residual_covariances = style@covariances
    )
    x@error_labels <- path_error_labels(x)

    # intercepts: a triangle beside each variable, placed once its variance
    # or error node is known (path_place_intercepts(), from path_rebuild())
    int_est <- character(0)
    if (nrow(ints) > 0) {
      both <- path_estimate_labels(
        structure(dplyr::bind_rows(pt, ints), fixed_coefficients = attr(pt, "fixed_coefficients")),
        estimates,
        signif,
        call = call
      )
      int_est <- path_text(utils::tail(both, nrow(ints)))
      x@intercepts <- path_bind(purrr::map(ints$lhs, \(v) {
        intercept(label = "1", id = paste0("1_", v))
      }))
    }

    # Each connector is kept as a recipe: its maker, its label and id, what it
    # connects, and settings given later with restyle(). Its geometry (the
    # nodes, and directions and curvature that depend on the layout) is
    # filled in from the diagram by path_geometry(), so it can be redone when
    # a node is moved.
    recipe <- function(maker, role, vars, label, id) {
      list(
        maker = maker,
        role = role,
        vars = vars,
        args = list(label = label, id = id),
        settings = list()
      )
    }
    recipes <- list()
    edge_est <- est[is_edge]
    for (i in seq_len(nrow(edges))) {
      pid <- paste(edges$lhs[i], edges$op[i], edges$rhs[i])
      from <- if (edges$op[i] == "=~") edges$lhs[i] else edges$rhs[i]
      role <- if (edges$op[i] == "=~") "loading" else "regression"
      recipes[[pid]] <- recipe(
        "path",
        role,
        c(from, edge_to[i]),
        path_label(edge_est[i]),
        pid
      )
    }
    # the label of a moderated path is out of the way of the arrow
    for (pid in unique(paste(mods$y, "~", mods$x))) {
      if (S7::S7_inherits(recipes[[pid]]$args$label, ob_label)) {
        ends <- mods$at[paste(mods$y, "~", mods$x) == pid]
        recipes[[pid]]$args$label@position <- max(0.15, min(0.3, min(ends) - 0.25))
      }
    }
    for (v in self$lhs[has_error]) {
      pid <- paste0("e_", v, " -> ", v)
      on_path <- if (style@show_ones) {
        "1"
      } else if (shows("path")) {
        value[match(v, self$lhs)]
      } else {
        ""
      }
      recipes[[pid]] <- recipe("path", "error", v, path_label(on_path), pid)
      if (missing(path) && !identical(style, residual_style("error"))) {
        # these are short
        recipes[[pid]]$args$resect <- 1
      }
    }
    for (i in seq_len(nrow(ints))) {
      v <- ints$lhs[i]
      pid <- paste(v, "~1")
      recipes[[pid]] <- recipe("path", "intercept", v, path_label(int_est[i]), pid)
    }
    if (residuals == "error" && shows("loop")) {
      for (i in which(has_error)) {
        v <- self$lhs[i]
        pid <- paste(v, "~~", v)
        recipes[[pid]] <- recipe("variance", "variance", v, value[i], pid)
        recipes[[pid]]$on_error <- TRUE
        # large enough for its arrowheads on a small node
        recipes[[pid]]$args$looseness <- 3
      }
    }
    loops <- (residuals == "variance" & has_residual) |
      (residuals != "none" & !endogenous & style@exogenous == "variance")
    for (i in which(loops)) {
      v <- self$lhs[i]
      pid <- paste(v, "~~", v)
      text <- if (!endogenous[i]) self_est[i] else if (shows("beside")) value[i] else ""
      recipes[[pid]] <- recipe("variance", "variance", v, text, pid)
    }
    is_pair <- pt$op == "~~" & pt$lhs != pt$rhs
    pairs <- pt[is_pair, , drop = FALSE]
    pair_est <- est[is_pair]
    for (i in seq_len(nrow(pairs))) {
      pid <- paste(pairs$lhs[i], "~~", pairs$rhs[i])
      recipes[[pid]] <- recipe(
        "covariance",
        "covariance",
        c(pairs$lhs[i], pairs$rhs[i]),
        path_label(pair_est[i]),
        pid
      )
    }
    x@recipes <- recipes
    if (residuals != "none") {
      x <- path_clear_sides(x)
    }
    x <- path_place_moderators(x, mods, outside, split(main$lhs, main$rhs))
    recipes <- x@recipes
    for (i in seq_len(nrow(main))) {
      pid <- paste(main$lhs[i], "~", main$rhs[i])
      recipes[[pid]] <- recipe(
        "path",
        "regression",
        c(main$rhs[i], main$lhs[i]),
        path_label(main$label_text[i]),
        pid
      )
    }
    for (i in seq_len(nrow(mods))) {
      pid <- paste(mods$y[i], "~", mods$product[i])
      recipes[[pid]] <- recipe(
        "path",
        "moderation",
        c(mods$w[i], mods$y[i]),
        path_label(mods$label[i]),
        pid
      )
      recipes[[pid]]$on_path <- paste(mods$y[i], "~", mods$x[i])
      recipes[[pid]]$at <- mods$at[i]
      if (missing(path)) {
        # near the path it ends on
        recipes[[pid]]$args$resect <- 1
      }
    }
    x@recipes <- recipes
    x <- path_spread_moderator_labels(x, rebuild = FALSE)
    recipes <- x@recipes
    if (any(has_error)) {
      for (v in self$lhs[has_error]) {
        x@errors[paste0("e_", v)] <- path_place_error(x, v)
      }
      x@error_labels <- path_error_labels(x)
    }
    x <- path_rebuild(x, names(recipes))
    if (!rlang::is_bool(align_loadings)) {
      cli::cli_abort(
        "{.arg align_loadings} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {align_loadings}}.",
        call = call
      )
    }
    has_loadings <- any(vapply(recipes, \(r) r$role == "loading", logical(1)))
    if (align_loadings && has_loadings) {
      x <- align_labels(x, "loadings", position = loading_position)
    }
    x
  }
)

#' The part of a path diagram that a maker's objects go in
#' @keywords internal
#' @noRd
path_part <- function(maker) {
  switch(
    maker,
    path = "paths",
    variance = "variances",
    covariance = "covariances"
  )
}

#' A node of a path diagram by name, without its style (for connectors)
#' @keywords internal
#' @noRd
path_node <- function(x, v) {
  # while path_rebuild() makes connectors, the nodes do not change, so each
  # is made bare once (a connector asks for its nodes several times)
  cache <- path_node_cache$nodes
  if (!is.null(cache)) {
    node <- cache[[v]]
    if (is.null(node)) {
      node <- path_node_uncached(x, v)
      path_node_cache$nodes[[v]] <- node
    }
    return(node)
  }
  path_node_uncached(x, v)
}

# the bare nodes of the diagram path_rebuild() is making connectors for
path_node_cache <- new.env(parent = emptyenv())

path_node_uncached <- function(x, v) {
  if (startsWith(v, "e_") && !(v %in% x@layout$id)) {
    return(path_bare_of(x@errors, v))
  }
  if (startsWith(v, "1_") && !(v %in% x@layout$id)) {
    return(path_bare(x@intercepts[v]))
  }
  type <- x@layout$type[match(v, x@layout$id)]
  if (type == "intercept") {
    return(path_bare(x@intercepts[v]))
  }
  path_bare_of(if (type == "latent") x@latent else x@observed, v)
}

#' path_bare() of the shape with id `v`, made from the shapes' properties
#' for circles and ellipses rather than from `o[v]`, which makes the whole
#' styled shape first
#' @keywords internal
#' @noRd
path_bare_of <- function(o, v) {
  is_ellipse <- S7::S7_inherits(o, ob_ellipse)
  if (!is_ellipse && !S7::S7_inherits(o, ob_circle)) {
    return(path_bare(o[v]))
  }
  k <- match(v, o@id)
  if (length(k) != 1 || is.na(k)) {
    return(path_bare(o[v]))
  }
  pick <- \(p) if (length(p) == 1) p else p[k]
  center <- o@center
  center <- ob_point(center@x[k], center@y[k])
  if (is_ellipse) {
    ob_ellipse(
      center = center,
      a = pick(o@a),
      b = pick(o@b),
      angle = pick(o@angle),
      m1 = pick(o@m1),
      m2 = pick(o@m2),
      id = o@id[k]
    )
  } else {
    ob_circle(center = center, radius = pick(o@radius), id = o@id[k])
  }
}

#' The arguments of a connector that depend on the layout: its nodes, and
#' the direction of a variance, the arc of a path that passes over nodes,
#' and the side, angle, and looseness of a covariance
#' @keywords internal
#' @noRd
path_geometry <- function(x, r, reach = NULL, call = rlang::caller_env()) {
  lay <- x@layout
  args <- r$args
  if (r$role %in% c("loading", "regression")) {
    args$from <- path_node(x, r$vars[1])
    args$to <- path_node(x, r$vars[2])
    args$arc_bend <- path_bend(x, r, reach = reach)
    back <- path_way_back(x, r)
    if (!is.null(back) && is.null(args$arc_bend) && !any(c("from", "to", "arc_bend") %in% names(r$settings))) {
      beside <- path_beside(x, r, back, args$label)
      args[names(beside)] <- beside
    }
  } else if (r$role == "moderation") {
    ends <- path_moderation_ends(x, r, reach = reach)
    args[names(ends)] <- ends
    # (where on the path it ends, which its maker is given as a point)
    r$settings$to_position <- NULL
  } else if (r$role == "error") {
    args$from <- path_node(x, paste0("e_", r$vars))
    args$to <- path_node(x, r$vars)
  } else if (r$role == "intercept") {
    args$from <- path_node(x, paste0("1_", r$vars))
    args$to <- path_node(x, r$vars)
  } else if (r$role == "variance") {
    v <- r$vars
    args$x <- path_node(x, if (isTRUE(r$on_error)) paste0("e_", v) else v)
    # the side given with restyle(), if any, or the outer side
    where <- r$settings$where %||% x@outward[[v]]
    if (!S7::S7_inherits(where, ob_angle)) {
      where <- degree(where)
    }
    args$where <- x@outward[[v]]
    args$label <- path_label(args$label, outward = where@degree)
  } else if (r$role == "covariance" && isTRUE(r$on_error)) {
    ends <- multilevel_covariance(x, r)
    args[names(ends)] <- ends
  } else if (r$role == "covariance" && path_joins_errors(x, r)) {
    ends <- path_error_covariance(x, r)
    args[names(ends)] <- ends
  } else if (r$role == "covariance") {
    e <- path_cov_ends(x, r)
    args$x <- path_node(x, e$a)
    args$y <- path_node(x, e$b)
    # The angle, from the line between the nodes, at which the curve leaves
    # them: 45 degrees, to leave room for variances on the outer sides;
    # wider over skipped nodes, so the arrowheads do not land where those of
    # neighboring covariances do, and the curve rises above the variances of
    # the nodes in between; 90 degrees (the outer sides) when the sides are
    # free. Neighboring observed variables with residuals on that side are too
    # close for a curve at 45 degrees (it would join their facing corners), so
    # the curve leaves at 55 degrees, deep enough to clear the residuals, and
    # nested inside curves from the same node over skipped nodes (60 and up)
    widened <- !e$free && (e$skipped > 0 || e$crowded)
    theta <- if (e$free) {
      90
    } else if (e$crowded) {
      55
    } else if (widened) {
      min(45 + 15 * e$skipped, 75)
    } else {
      45
    }
    if (e$free) {
      # ends spread along the free sides, so that covariances sharing a
      # side do not meet there
      side <- atan2(e$v[[2]], e$v[[1]]) * 180 / pi + 90
      args$x <- path_side_point(x, e$a, e$b, side)
      args$y <- path_side_point(x, e$b, e$a, side)
      if (!path_draws_arc(x, r)) {
        args$theta <- theta
      }
    } else if (path_draws_arc(x, r)) {
      # An arc ignores theta and looseness (and warns). It is drawn between
      # the nodes themselves, as ob_covariance() draws it: on the circle
      # through their centers, cut at their edges. The order of the nodes
      # (from path_cov_ends()) makes it bulge away from the diagram's center.
      NULL
    } else if (widened) {
      span <- sqrt(sum(e$v^2))
      args$theta <- theta
      # loose enough to clear the variances of the skipped nodes at a
      # looseness of 1, times the looseness of the covariance maker
      args$looseness <- max(
        1,
        2 * path_clearance / (0.75 * sin(theta * pi / 180) * span)
      ) * path_maker_looseness(x@makers[[r$maker]])
    }
  }
  args <- Filter(Negate(is.null), args)
  # settings given with restyle() win over the computed ones
  args[names(r$settings)] <- r$settings
  path_anchor_ends(x, r, args, call = call)
}

#' Ends of a connector set with restyle() as anchors
#'
#' `from` and `to` given as an anchor (a name such as `"north"`, or an
#' angle) are looked up on the node each time the connector is made, so
#' they follow the node when it moves. For a covariance, `from` is the
#' first variable of its id and `to` the second; when only one end is
#' anchored, the other is where the curve would otherwise leave its node.
#' @keywords internal
#' @noRd
path_anchor_ends <- function(x, r, args, call = rlang::caller_env()) {
  ends <- switch(
    r$role,
    loading = ,
    regression = list(from = r$vars[1], to = r$vars[2]),
    moderation = list(from = r$vars[1]),
    error = list(from = paste0("e_", r$vars), to = r$vars),
    intercept = list(from = paste0("1_", r$vars), to = r$vars),
    covariance = list(from = r$vars[1], to = r$vars[2]),
    NULL
  )
  on_error <- path_joins_errors(x, r)
  if (on_error) {
    ends <- lapply(ends, \(v) paste0("e_", v))
  }
  if (is.null(ends)) {
    return(args)
  }
  is_anchor <- \(a) {
    is.character(a) || is.numeric(a) || S7::S7_inherits(a, ob_angle)
  }
  anchored <- Filter(\(e) is_anchor(r$settings[[e]]), intersect(c("from", "to"), names(ends)))
  if (length(anchored) == 0) {
    return(args)
  }
  points <- lapply(stats::setNames(anchored, anchored), \(e) {
    path_anchor(path_node(x, ends[[e]]), r$settings[[e]], e, call)
  })
  if (r$role != "covariance") {
    args[anchored] <- points
    return(args)
  }
  # a covariance is made from `x` and `y`, in the order it is drawn
  args$from <- NULL
  args$to <- NULL
  slot <- if (isTRUE(r$on_error)) {
    \(e) if (e == "to") "x" else "y"
  } else {
    first <- if (on_error) path_error_cov_ends(x, r)$a else path_cov_ends(x, r)$a
    \(e) if (r$vars[if (e == "from") 1 else 2] == first) "x" else "y"
  }
  for (e in anchored) {
    args[[slot(e)]] <- points[[e]]
  }
  # the other end, if still a node, becomes the point the curve leaves from
  for (k in c("x", "y")) {
    if (!S7::S7_inherits(args[[k]], ob_point)) {
      other <- if (k == "x") args$y else args$x
      theta <- args$theta %||% 45
      d <- (other - args[[k]]@center)@theta@degree
      args[[k]] <- args[[k]]@point_at(
        degree(if (k == "x") d + theta else d + theta * -1)
      )
    }
  }
  args
}

#' A point on a node at an anchor: a named point of the node (e.g.,
#' `"north"` or `"northeast"` of a rectangle), or the point at an angle
#' (a name such as `"left"`, a number of degrees, or an `ob_angle`)
#' @keywords internal
#' @noRd
path_anchor <- function(node, a, arg, call) {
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

#' The ends of a covariance, in the order in which it is drawn
#'
#' The curve bulges to the left of `a` -> `b`, away from the middle of the
#' layout. `v` is the vector from `a` to `b` in the layout, `skipped` the
#' number of nodes between them, and `free` whether they are observed
#' variables of the same rank and neither has a variance or error node on
#' its outer side. Covariances of latent variables are never free: they
#' leave their nodes as they would beside variances, which suits the round
#' nodes better than ends spread along a side.
#' @keywords internal
#' @noRd
path_cov_ends <- function(x, r) {
  lay <- x@layout
  a <- r$vars[1]
  b <- r$vars[2]
  pa <- unlist(lay[lay$id == a, c("x", "y")])
  pb <- unlist(lay[lay$id == b, c("x", "y")])
  v <- pb - pa
  w <- c(mean(lay$x), mean(lay$y)) - (pa + pb) / 2
  if (-v[[2]] * w[[1]] + v[[1]] * w[[2]] > 0) {
    tmp <- a
    a <- b
    b <- tmp
    v <- -v
  }
  # a variable moved with place() or nudge() is in no layer (`NA`)
  same_rank <- isTRUE(lay$rank[lay$id == a] == lay$rank[lay$id == b])
  # the side the curve bulges toward, and whether a variance or error node
  # of either variable is there
  side <- atan2(v[[2]], v[[1]]) * 180 / pi + 90
  occupied <- vapply(c(a, b), \(n) {
    at <- path_residual_side(x, n)
    !is.null(at) && abs(((at - side + 180) %% 360) - 180) < 45
  }, logical(1))
  latent <- lay$type[match(c(a, b), lay$id)] == "latent"
  skipped <- path_skipped(lay, a, b)
  list(
    a = a,
    b = b,
    v = v,
    skipped = skipped,
    free = same_rank && !any(occupied) && !any(latent),
    # observed neighbors with a residual on the side the curve bulges to:
    # their facing corners are too close for a curve at 45 degrees
    crowded = same_rank && skipped == 0 && any(occupied) && !any(latent)
  )
}

#' The side (degrees) of a variable's variance or error node, or `NULL` if
#' it has neither
#' @keywords internal
#' @noRd
path_residual_side <- function(x, v) {
  variance <- x@recipes[[paste(v, "~~", v)]]
  if (!is.null(variance)) {
    where <- variance$settings$where %||% x@outward[[v]]
    if (!S7::S7_inherits(where, ob_angle)) {
      where <- degree(where)
    }
    return(where@degree)
  }
  if (!is.null(x@recipes[[paste0("e_", v, " -> ", v)]])) {
    return(path_error_where(x, v))
  }
  NULL
}

#' Where a covariance with a free side meets node `v`
#'
#' The covariances that meet `v` on its free side (at angle `side`, in
#' degrees) are spread evenly along it. They are ordered so that the curves
#' nest: the nearer the other node, the nearer the end is to it.
#' @keywords internal
#' @noRd
path_side_point <- function(x, v, partner, side) {
  lay <- x@layout
  partners <- character(0)
  for (r in x@recipes) {
    if (r$role == "covariance" && v %in% r$vars && path_cov_ends(x, r)$free) {
      partners <- c(partners, setdiff(r$vars, v))
    }
  }
  node <- path_node(x, v)
  mid <- node@point_at(degree(side))
  if (length(partners) < 2) {
    return(mid)
  }
  # along the side
  t <- c(cos((side - 90) * pi / 180), sin((side - 90) * pi / 180))
  pv <- unlist(lay[lay$id == v, c("x", "y")])
  key <- vapply(
    partners,
    \(p) sum((unlist(lay[lay$id == p, c("x", "y")]) - pv) * t),
    numeric(1)
  )
  partners <- partners[order(1 / key)]
  k <- length(partners)
  extent <- (node@point_at(degree(side + 90)) -
    node@point_at(degree(side - 90)))@r
  offset <- (match(partner, partners) - (k + 1) / 2) * extent / (k + 1)
  target <- mid + ob_point(offset * t[1], offset * t[2])
  node@point_at((target - node@center)@theta)
}

#' Does a covariance's recipe draw an arc?
#'
#' It does when `arc_bend` is set with `restyle()`, given to the connector, or
#' made a default of its maker (e.g., with `redefault()`).
#' @keywords internal
#' @noRd
path_draws_arc <- function(x, r) {
  ab <- r$settings$arc_bend %||% r$args$arc_bend
  if (is.null(ab)) {
    maker <- x@makers[[r$maker]]
    f <- formals(maker)$arc_bend
    ab <- tryCatch(eval(f, environment(maker)), error = \(e) NULL)
  }
  !is.null(ab)
}

#' Run `f(x)`, rebuilding connectors once at the end
#'
#' Restyling sets recipes and nodes step by step, and each step would
#' rebuild the connectors it touches (and line up the labels again). A
#' connector is made from its recipe and the nodes alone, so within `f` the
#' rebuilds are only noted (path_rebuild()), and the connectors noted are
#' rebuilt once, from the final recipes and nodes. `f` must not read the
#' connectors it has restyled. Nested calls rebuild at the outermost end.
#' @keywords internal
#' @noRd
path_deferred <- function(x, f, call = rlang::caller_env()) {
  if (!is.null(path_defer$ids)) {
    return(f(x))
  }
  path_defer$ids <- character(0)
  on.exit(path_defer$ids <- NULL, add = TRUE)
  x <- f(x)
  ids <- path_defer$ids
  path_defer$ids <- NULL
  if (length(ids) > 0) {
    x <- path_rebuild(x, ids, call = call)
  }
  x
}

# the connectors noted for path_deferred() to rebuild (NULL outside it)
path_defer <- new.env(parent = emptyenv())

#' Rebuild the connectors with the given ids from their recipes, and put
#' them where the old ones were, so that the other connectors keep any
#' changes made to them
#' @keywords internal
#' @noRd
path_rebuild <- function(x, ids, call = rlang::caller_env()) {
  # within path_deferred(), the ids are noted and rebuilt once at its end
  if (!is.null(path_defer$ids)) {
    path_defer$ids <- union(path_defer$ids, ids)
    return(x)
  }
  # the intercepts of the variables touched go beside them again, as their
  # variances may have moved, and so are redrawn
  touched <- unique(unlist(lapply(x@recipes[ids], \(r) r$vars)))
  int_ids <- names(x@recipes)[vapply(
    x@recipes,
    \(r) r$role == "intercept" && r$vars %in% touched,
    logical(1)
  )]
  x <- path_place_intercepts(x, vapply(x@recipes[int_ids], \(r) r$vars, character(1)))
  ids <- union(ids, int_ids)
  # moderators' arrows end on paths, so they follow them
  ids <- union(ids, path_moderating(x, ids))
  # the nodes stay put while the connectors are made (path_node()); the
  # cache is dropped when they are done, and restored for an outer rebuild
  outer_cache <- path_node_cache$nodes
  path_node_cache$nodes <- list()
  on.exit(path_node_cache$nodes <- outer_cache, add = TRUE)
  for (step in c("paths", "moderations", "variances", "covariances")) {
    # (moderators' arrows come after the paths that they end on)
    part <- if (step == "moderations") "paths" else step
    in_part <- ids[vapply(
      ids,
      \(pid) {
        path_part(x@recipes[[pid]]$maker) == part &&
          (part != "paths" || (x@recipes[[pid]]$role == "moderation") == (step == "moderations"))
      },
      logical(1)
    )]
    if (length(in_part) == 0) {
      next
    }
    objects <- path_objects(S7::prop(x, part))
    old_ids <- vapply(objects, \(o) o@id, character(1))
    # the sizes of the nodes, measured once for all the paths
    reach <- if (part == "paths") path_reaches(x)
    for (pid in in_part) {
      r <- x@recipes[[pid]]
      args <- path_geometry(x, r, reach = reach, call = call)
      # label styles given with restyle(), set before the connector is made,
      # which places its label by them (e.g., `position`), and again after,
      # in case the maker changed them
      if (length(r$label_settings) > 0 && S7::S7_inherits(args$label, ob_label)) {
        args$label <- path_set_label_props(args$label, r$label_settings, call)
      }
      made <- rlang::exec(x@makers[[r$maker]], !!!args)
      if (length(r$label_settings) > 0 && S7::S7_inherits(made@label, ob_label)) {
        made@label <- path_set_label_props(made@label, r$label_settings, call)
      }
      k <- match(pid, old_ids)
      if (is.na(k)) {
        objects[[length(objects) + 1]] <- made
        old_ids <- c(old_ids, pid)
      } else {
        objects[[k]] <- made
      }
    }
    S7::prop(x, part) <- path_bind(objects)
  }
  if (length(x@corner_text) > 0) {
    x@corner_labels <- path_corner_labels(x)
  }
  path_node_cache$nodes <- outer_cache
  # rebuilt paths get their labels from their recipes, so line them up again
  path_set_riders(path_realign(x, call = call), ids)
}

#' The objects of a part of a path diagram, as a list
#' @keywords internal
#' @noRd
path_objects <- function(o) {
  if (is.null(o)) {
    list()
  } else if (S7::S7_inherits(o, ob_shape_list)) {
    S7::S7_data(o)
  } else {
    unbind(o)
  }
}

#' Labels for the residual variances of error nodes, just beyond each node:
#' a variance loop on a node this small is too short for ggarrow to draw
#' @keywords internal
#' @noRd
path_error_labels <- function(x) {
  txt <- x@error_text[nzchar(x@error_text)]
  if (length(txt) == 0) {
    return(NULL)
  }
  # labels drawn before keep their style (e.g., from restyle() or `@`),
  # and only their text and place are made again
  old <- x@error_labels
  path_bind(purrr::map2(names(txt), unname(txt), \(v, lb) {
    id <- paste0("e_", v)
    side <- degree(path_error_where(x, v))
    center <- x@errors[id]@point_at(side)
    if (anyNA(center@color)) {
      # the node is not drawn, but its label is
      center <- ob_point(center@x, center@y)
    }
    polar_just <- ob_polar(side, r = 1.2)
    if (!is.null(old) && id %in% old@id) {
      kept <- old[id]
      kept@label <- lb
      kept@center <- center
      kept@polar_just <- polar_just
      return(kept)
    }
    ob_label(lb, center = center, polar_just = polar_just, id = id)
  }))
}

#' The side (degrees) of variable `v` on which its error node goes: the side
#' given with restyle(), or its outer side
#' @keywords internal
#' @noRd
path_error_where <- function(x, v) {
  x@error_where[[v]] %||% x@outward[[v]]
}

#' Place the error node of variable `v` beside node `from` (the variable),
#' on its side and at its distance
#' @keywords internal
#' @noRd
path_place_error <- function(x, v, from = path_node(x, v)) {
  sep <- unname(x@error_sep[v])
  spacing <- unname(x@error_spacing[v])
  path_put_error(
    x@errors[paste0("e_", v)],
    from = from,
    where = path_error_where(x, v),
    sep = if (is.na(sep)) path_default_error_sep else sep,
    spacing = if (is.na(spacing)) NULL else spacing
  )
}

#' Put error node `e` beside node `from` toward `where` (degrees): `sep`
#' from its edge, or, with `spacing`, that far from its center
#' @keywords internal
#' @noRd
path_put_error <- function(e, from, where, sep, spacing = NULL) {
  if (is.null(spacing)) {
    return(place(e, from = from, where = where, sep = sep))
  }
  e@center <- from@center + ob_polar(degree(where), r = spacing)
  e
}

#' The intercepts to draw: those of variables in the diagram, chosen by
#' `intercepts` (`NULL` for those written in the syntax, `TRUE` for all, or
#' `FALSE` for none)
#' @keywords internal
#' @noRd
path_chosen_intercepts <- function(pt, vars, intercepts, call = rlang::caller_env()) {
  if (!is.null(intercepts) && !rlang::is_bool(intercepts)) {
    cli::cli_abort(
      "{.arg intercepts} must be {.code NULL}, {.code TRUE}, or {.code FALSE}, not {.obj_type_friendly {intercepts}}.",
      call = call
    )
  }
  ints <- attr(pt, "intercepts")
  if (is.null(ints) || isFALSE(intercepts)) {
    return(pt[0, , drop = FALSE])
  }
  ints <- ints[ints$lhs %in% vars & !duplicated(ints$lhs), , drop = FALSE]
  if (is.null(intercepts) && "user" %in% names(ints)) {
    ints <- ints[!is.na(ints$user) & ints$user == 1, , drop = FALSE]
  }
  ints
}

# Distance from a variable's edge to its intercept's triangle
path_intercept_sep <- 1.75

#' The side (degrees) of a variable on which its intercept goes: its outer
#' side, or, if its variance (or error node) is there, beside it (45 degrees
#' either way, toward the outside of the diagram)
#' @keywords internal
#' @noRd
path_intercept_side <- function(x, v) {
  outward <- x@outward[[v]]
  side <- path_residual_side(x, v)
  if (is.null(side)) {
    return(outward)
  }
  lay <- x@layout
  k <- match(v, lay$id)
  away <- c(lay$x[k] - mean(range(lay$x)), lay$y[k] - mean(range(lay$y)))
  sides <- side + c(45, -45)
  score <- round(cos(sides * pi / 180) * away[1] + sin(sides * pi / 180) * away[2], 6)
  sides[which.max(score)] %% 360
}

#' Place the triangles of the intercepts of variables `vars` beside them
#' @keywords internal
#' @noRd
path_place_intercepts <- function(x, vars) {
  if (is.null(x@intercepts) || length(vars) == 0) {
    return(x)
  }
  for (v in vars) {
    id <- paste0("1_", v)
    if (id %in% x@intercepts@id) {
      x@intercepts[id] <- place(
        x@intercepts[id],
        from = path_node(x, v),
        where = path_intercept_side(x, v),
        sep = path_intercept_sep
      )
    }
  }
  x
}

# How far a curve that passes over nodes rises above them: a node's
# half-width, its variance loop, and the loop's label
path_clearance <- 4

#' The default looseness of a covariance maker
#'
#' The `looseness` default of the function given as `covariance` (e.g.,
#' `redefault(ob_covariance, looseness = 0.5)`), or 1 if it has none that
#' is a positive number.
#' @keywords internal
#' @noRd
path_maker_looseness <- function(maker) {
  value <- tryCatch(
    eval(formals(maker)$looseness, envir = environment(maker)),
    error = function(e) NULL
  )
  if (is.numeric(value) && length(value) == 1 && is.finite(value) && value > 0) {
    value
  } else {
    1
  }
}

#' Number of nodes between two variables in the same layer (0 if they are
#' neighbors or in different layers)
#' @keywords internal
#' @noRd
path_skipped <- function(lay, a, b) {
  ra <- lay[lay$id == a, ]
  rb <- lay[lay$id == b, ]
  if (is.na(ra$rank) || is.na(rb$rank) || ra$rank != rb$rank) {
    return(0L)
  }
  max(0L, abs(ra$order - rb$order) - 1L)
}

#' The `arc_bend` for a path from `f` to `t` that passes over nodes in its
#' layer, bulging forward (away from the first layer); `NULL` for other
#' paths. A positive `arc_bend` bulges to the right of the path's
#' direction.
#' @keywords internal
#' @noRd
path_skip_bend <- function(x, f, t) {
  lay <- x@layout
  if (path_skipped(lay, f, t) == 0) {
    return(NULL)
  }
  forward <- switch(
    x@direction,
    up = c(0, 1),
    down = c(0, -1),
    right = c(1, 0),
    left = c(-1, 0)
  )
  pf <- unlist(lay[lay$id == f, c("x", "y")])
  pt <- unlist(lay[lay$id == t, c("x", "y")])
  v <- pt - pf
  span <- sqrt(sum(v^2))
  # the bulge (sagitta) is about arc_bend * span / 2
  size <- min(max(2 * path_arc_height(x, f, t, forward) / span, 0.2), 0.9)
  left <- c(-v[[2]], v[[1]])
  if (sum(left * forward) > 0) -size else size
}

#' The `arc_bend` for a path from `f` to `t` whose straight line would cross
#' other nodes, so that it bends around them; `NULL` if it crosses none, or
#' if it passes between nodes on both sides (a lane between them). It
#' bulges away from the nodes it crosses (from a node it crosses through
#' the middle, away from that node's variance), far enough to clear them.
#' @param around bulge toward the variance of a node crossed through the
#'   middle instead, and clear it, too
#' @keywords internal
#' @noRd
path_cross_bend <- function(x, f, t, reach = NULL, around = FALSE) {
  reach <- reach %||% path_reaches(x)
  lay <- x@layout
  pf <- unlist(lay[lay$id == f, c("x", "y")])
  pt <- unlist(lay[lay$id == t, c("x", "y")])
  v <- pt - pf
  span <- sqrt(sum(v^2))
  if (span == 0) {
    return(NULL)
  }
  along <- v / span
  right <- c(along[[2]], -along[[1]])
  # room for the path's label, too
  margin <- 0.4
  hits <- NULL
  for (n in setdiff(lay$id, c(f, t))) {
    w <- unlist(lay[lay$id == n, c("x", "y")]) - pf
    pos <- sum(w * along) / span
    if (pos <= 0.05 || pos >= 0.95) {
      next
    }
    d <- sum(w * right)
    reach_n <- reach[[n]] + margin
    if (abs(d) < reach_n) {
      hits <- rbind(hits, data.frame(id = n, pos = pos, d = d, reach = reach_n))
    }
  }
  if (is.null(hits)) {
    return(NULL)
  }
  tol <- 1e-6
  if (any(hits$d > tol) && any(hits$d < -tol)) {
    return(NULL)
  }
  side <- if (any(hits$d > tol)) {
    # nodes to the right: bulge left
    -1
  } else if (any(hits$d < -tol)) {
    1
  } else {
    # through the middle: away from the first crossed node's variance
    o <- x@outward[[hits$id[1]]] * pi / 180
    away <- if (sum(c(cos(o), sin(o)) * right) > 0) -1 else 1
    if (around) {
      hits$reach <- hits$reach + if (is.null(x@errors)) 2.2 else 2.8
      -away
    } else {
      away
    }
  }
  # a circular arc's distance from its chord at position p is about
  # 4 * p * (1 - p) times its sagitta
  sagitta <- max((hits$reach - abs(hits$d)) / (4 * hits$pos * (1 - hits$pos)))
  side * min(2 * sagitta / span, 1)
}

#' A copy of a node with its geometry but none of its style, for making
#' connectors (which would otherwise take on the node's style, ARG-2a)
#' @keywords internal
#' @noRd
path_bare <- function(o) {
  center <- ob_point(o@center@x, o@center@y)
  if (S7::S7_inherits(o, ob_ellipse)) {
    ob_ellipse(
      center = center,
      a = o@a,
      b = o@b,
      angle = o@angle,
      m1 = o@m1,
      m2 = o@m2,
      id = o@id
    )
  } else if (S7::S7_inherits(o, ob_circle)) {
    ob_circle(center = center, radius = o@radius, id = o@id)
  } else {
    o
  }
}

#' Direction of a layout, read back from its coordinates
#' @keywords internal
#' @noRd
path_direction <- function(lay) {
  if (!is.null(attr(lay, "direction"))) {
    return(attr(lay, "direction"))
  }
  if (max(lay$rank) == 1) {
    return("up")
  }
  first <- lay[lay$rank == 1, ]
  last <- lay[lay$rank == max(lay$rank), ]
  dx <- mean(last$x) - mean(first$x)
  dy <- mean(last$y) - mean(first$y)
  if (abs(dy) >= abs(dx)) {
    if (dy > 0) "up" else "down"
  } else {
    if (dx > 0) "right" else "left"
  }
}

#' Where each variable's variance (or error node) goes: back for the first
#' layer, forward for the last, and to the side in between. In a middle
#' layer, the variables at its ends point away from it (`start` for the
#' first, `side` for the last), and those between them to the side. So do
#' the first and last variables of a layer in which a path arcs over others.
#' @keywords internal
#' @noRd
path_outward <- function(lay, direction) {
  angles <- switch(
    direction,
    up = c(back = 270, forward = 90, side = 0, start = 180),
    down = c(back = 90, forward = 270, side = 0, start = 180),
    right = c(back = 180, forward = 0, side = 270, start = 90),
    left = c(back = 0, forward = 180, side = 270, start = 90)
  )
  last <- max(lay$rank)
  n_in_rank <- stats::ave(lay$order, lay$rank, FUN = length)
  a <- ifelse(
    lay$rank == 1,
    angles[["back"]],
    ifelse(
      lay$rank == last,
      angles[["forward"]],
      ifelse(n_in_rank > 1 & lay$order == 1, angles[["start"]], angles[["side"]])
    )
  )
  out <- stats::setNames(as.list(a), lay$id)
  arced <- attr(lay, "arced")
  out[arced$first] <- angles[["start"]]
  out[arced$last] <- angles[["side"]]
  out
}

#' The estimates shown, when `estimates` is not given
#' @keywords internal
#' @noRd
path_estimate_kind <- function(pt, estimates) {
  if (isFALSE(estimates)) {
    "none"
  } else if (!is.null(estimates)) {
    estimates
  } else if ("std.all" %in% names(pt)) {
    "std.all"
  } else if (isTRUE(attr(pt, "fixed_coefficients"))) {
    # coefficients written in the model syntax, not standardized
    "est"
  } else {
    "none"
  }
}

#' Estimate labels, one per row of the parameter table ("" if none)
#' @keywords internal
#' @noRd
path_estimate_labels <- function(
  pt,
  estimates,
  signif,
  call = rlang::caller_env()
) {
  choices <- c("std.all", "est", "std.lv", "none")
  estimates <- false_to_none(estimates, "estimates", choices, call = call)
  estimates <- path_estimate_kind(pt, estimates)
  estimates <- rlang::arg_match(estimates, choices, error_call = call)
  if (estimates == "none") {
    return(path_name_labels(pt, rep("", nrow(pt))))
  }
  if (!(estimates %in% names(pt))) {
    cli::cli_abort(
      c(
        "{.arg model} has no {.val {estimates}} estimates.",
        i = "Give a fitted model, or use {.code estimates = \"none\"}."
      ),
      call = call
    )
  }
  x <- pt[[estimates]]
  out <- if (estimates == "est") {
    # a parameter fixed in the model (lavaan's `free` is 0) shows the value
    # it was fixed to, as it would be written (`1`, `0.5`, `1.25`), so that
    # set and estimated values can be told apart; estimates keep two
    # decimals (`1.00`). Floating-point noise is rounded away first.
    fixed <- if ("free" %in% names(pt)) {
      !is.na(pt$free) & pt$free == 0
    } else {
      rep(FALSE, length(x))
    }
    ifelse(
      fixed,
      scales::number(round(x, 10), accuracy = 0.01, drop0trailing = TRUE),
      scales::number(x, accuracy = 0.01)
    ) |>
      # a true minus sign, as for standardized estimates
      sub(pattern = "^-", replacement = "\u2212")
  } else {
    # values fixed at 0 or 1 show without decimals (`1`), and estimates
    # that round to them keep them (`1.00`). Floating-point noise is
    # rounded away first, because lavaan can give a value fixed at 1 as
    # 0.99999999999999989.
    round_probability(round(x, 10), accuracy = 0.01, round_zero_one = TRUE)
  }
  out[is.na(x)] <- ""
  if (isTRUE(signif) && "pvalue" %in% names(pt)) {
    p <- pt$pvalue
    stars <- ifelse(
      is.na(p),
      "",
      ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "")))
    )
    out <- paste0(out, stars)
  }
  path_name_labels(pt, out)
}

#' A function applied to the text of the labels of connectors, from
#' `path_labels` (the identity if it is `NULL`). Empty labels are left
#' empty, and labels for which it returns `NA` keep their text.
#' @keywords internal
#' @noRd
path_label_function <- function(path_labels, call = rlang::caller_env(), arg = "path_labels") {
  if (is.null(path_labels)) {
    return(identity)
  }
  if (!is.function(path_labels) && !rlang::is_formula(path_labels)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or a function, not {.obj_type_friendly {path_labels}}.",
      call = call
    )
  }
  fn <- rlang::as_function(path_labels, call = call)
  function(text) {
    shown <- !is.na(text) & nzchar(text)
    if (!any(shown)) {
      return(text)
    }
    out <- fn(text[shown])
    if (!is.character(out) || length(out) != sum(shown)) {
      cli::cli_abort(
        c(
          "A function in {.arg {arg}} must return a character vector with one label for each label it is given.",
          i = "Given {sum(shown)} label{?s}, it returned {.obj_type_friendly {out}} of length {length(out)}."
        ),
        call = call
      )
    }
    keep <- is.na(out)
    out[keep] <- text[shown][keep]
    text[shown] <- out
    text
  }
}

#' Node labels as a named character vector: `labels` as given, or a
#' function (or formula) applied to the names of all variables at once
#' @keywords internal
#' @noRd
path_node_labels <- function(labels, vars, call = rlang::caller_env()) {
  if (is.null(labels)) {
    return(NULL)
  }
  if (is.function(labels) || rlang::is_formula(labels)) {
    fn <- rlang::as_function(labels, call = call)
    out <- fn(vars)
    if (!is.character(out) || length(out) != length(vars)) {
      cli::cli_abort(
        c(
          "A function in {.arg labels} must return a character vector with one label for each variable.",
          i = "Given {length(vars)} variable name{?s}, it returned {.obj_type_friendly {out}} of length {length(out)}."
        ),
        call = call
      )
    }
    out[is.na(out)] <- vars[is.na(out)]
    return(stats::setNames(unname(out), vars))
  }
  if (!is.character(labels) || is.null(names(labels))) {
    cli::cli_abort(
      "{.arg labels} must be a named character vector or a function, not {.obj_type_friendly {labels}}.",
      call = call
    )
  }
  labels
}

#' The width and height of each variable's node, made at the origin with
#' its maker and label
#' @returns a data frame: `id`, `width`, `height`
#' @keywords internal
#' @noRd
path_node_sizes <- function(pt, observed, latent, node_label) {
  vars <- path_variables(pt)
  latents <- unique(pt$lhs[pt$op == "=~"])
  measure <- function(fn, ids) {
    if (length(ids) == 0) {
      return(NULL)
    }
    nodes <- fn(
      center = ob_point(rep(0, length(ids)), 0),
      label = node_label(ids),
      id = ids
    )
    boxes <- lapply(unbind(nodes), \(o) o@bounding_box)
    data.frame(
      id = ids,
      width = vapply(boxes, \(b) b@width, numeric(1)),
      height = vapply(boxes, \(b) b@height, numeric(1))
    )
  }
  rbind(
    measure(observed, setdiff(vars, latents)),
    measure(latent, intersect(vars, latents))
  )
}

#' The larger side of a layout, nodes included
#' @keywords internal
#' @noRd
path_layout_side <- function(lay) {
  max(diff(range(lay$x)), diff(range(lay$y))) + 2 * path_latent_half
}

#' Labels of paths, with their estimated sizes, for the layout
#' @keywords internal
#' @noRd
path_label_sizes <- function(pt, est, lay) {
  is_edge <- pt$op %in% c("=~", "~")
  d <- data.frame(
    from = ifelse(pt$op == "=~", pt$lhs, pt$rhs)[is_edge],
    to = ifelse(pt$op == "=~", pt$rhs, pt$lhs)[is_edge]
  )
  cbind(d, path_text_size(est[is_edge], em = path_em(lay)))
}

#' Where a parameter has no number to show, its label in the model syntax
#' (e.g., `a` in `y ~ a*x`), if it has one
#' @keywords internal
#' @noRd
path_name_labels <- function(pt, out) {
  if (!"label" %in% names(pt)) {
    return(out)
  }
  named <- !is.na(pt$label) & nzchar(pt$label) & !nzchar(out)
  out[named] <- pt$label[named]
  out
}

#' A path label, or none. With `outward` (degrees), the label is justified
#' to sit beyond its anchor in that direction (used for variances, so the
#' label does not cover the loop).
#' @keywords internal
#' @noRd
path_label <- function(lb, outward = NULL) {
  if (length(lb) == 0 || !nzchar(lb)) {
    return(character(0))
  }
  if (is.null(outward)) {
    ob_label(lb, angle = 0)
  } else {
    ob_label(lb, angle = 0, polar_just = ob_polar(degree(outward), r = 1.2))
  }
}

#' Bind a list of objects, or NULL if there are none
#' @keywords internal
#' @noRd
path_bind <- function(x) {
  if (length(x) == 0) {
    return(NULL)
  }
  shape_list_simplify(x)
}

# methods ----

#' @keywords internal
#' @noRd
path_diagram_parts <- function(x) {
  parts <- lapply(
    stats::setNames(path_diagram_part_names, path_diagram_part_names),
    \(nm) S7::prop(x, nm)
  )
  Filter(Negate(is.null), parts)
}

S7::method(
  update_ggplot,
  list(ob_path_diagram, class_ggplot)
) <- function(object, plot, ...) {
  if (length(object@groups) > 0) {
    return(path_add_groups(object, plot))
  }
  parts <- path_diagram_parts(object)
  on_paths <- any(vapply(object@recipes, \(r) !is.null(r$rider), logical(1)))
  for (nm in names(parts)) {
    layers <- if (nm %in% c("observed", "latent")) {
      path_node_layers(object, nm)
    } else {
      unname(parts[nm])
    }
    for (i in seq_along(layers)) {
      g <- as.geom(layers[[i]])
      if (nm == "latent" && on_paths) {
        g <- mark_on_path(g)
      }
      # what is drawn over a node to show its shares is not another shape
      plot <- plot + if (i > 1) mark_node_part(g) else g
    }
  }
  plot
}

S7::method(print, ob_path_diagram) <- function(x, ...) {
  count <- function(o) {
    if (is.null(o)) {
      0L
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      length(o)
    } else {
      o@length
    }
  }
  cat("<ob_path_diagram>\n")
  parts <- c(
    observed = count(x@observed),
    latent = count(x@latent),
    errors = count(x@errors),
    "error labels" = count(x@error_labels),
    "corner labels" = if (length(x@corner_labels) > 0) count(x@corner_labels),
    intercepts = count(x@intercepts),
    paths = count(x@paths),
    variances = count(x@variances),
    covariances = count(x@covariances)
  )
  cat(paste0("* ", names(parts), ": ", parts, "\n"), sep = "")
  if (length(x@groups) > 0) {
    cat("* groups: ", paste(names(x@groups), collapse = ", "), "\n", sep = "")
  }
  cat("Add it to a plot with `ggdiagram() + x`.\n")
  invisible(x)
}

# restyle ----

#' Change parts of a path diagram
#'
#' Changes chosen parts of a diagram made by [ob_path_diagram()], as
#' described here, or by [ob_graph()], whose parts are chosen as its help
#' page describes.
#'
#' Rebuilds chosen paths, variances, or covariances of a diagram made by
#' [ob_path_diagram()] with new settings, keeping everything else (their ends,
#' labels, and placement, and all other parts) as it was. Settings are
#' passed to the function that made each part ([connect()],
#' [ob_variance()], or [ob_covariance()], or the functions given to
#' [ob_path_diagram()]), so they can be any of its arguments or style
#' properties, such as `looseness`, `color`, `linetype`, or `label`.
#'
#' Changes made by hand to the chosen parts (e.g., with `@color`) are
#' replaced, because the parts are rebuilt. Other parts keep them.
#'
#' A setting that is a vector with one value for each chosen part gives
#' each part its own value, in the order the parts were chosen (e.g.,
#' `restyle(dg, "latent variances", color = c("red", "gold", "blue"))`).
#' For settings whose value for one part is itself a vector (`gradient`,
#' `shade`, `pattern`, `shadow`, `label.margin`, and `label.padding`), give
#' a list with one for each part (e.g., `gradient = list(c("red", "gold"),
#' c("red", "blue"))`); a vector is one value for all.
#'
#' Variables (latent and observed variables, error nodes, and intercept
#' triangles) can be chosen too, by name or with keywords such as
#' `"latent"`. Their settings are set on them as `@` would set them (e.g.,
#' `fill`, `color`, `linewidth`, or `label`), so they must be properties of
#' the variables; a setting with one value for each chosen variable gives
#' each its own, in the order they were chosen. Settings that change their
#' size or shape (e.g., `radius`, or `a` and `b` for observed variables)
#' redraw the paths, variances, and covariances attached to them. Variables
#' are moved with [place()], not with `restyle()`. When variables and other
#' parts are chosen together, every setting must be a property of the
#' variables.
#'
#' Labels are chosen with label keywords: `"latent labels"`, `"observed
#' labels"`, and `"node labels"` for the names of variables; `"path
#' labels"`, `"loading labels"`, `"regression labels"`, `"intercept
#' labels"`, `"variance labels"`, and `"covariance labels"` for estimates;
#' and `"error labels"` for the residual variances beside error nodes. Their
#' settings are properties of [ob_label()] (e.g., `color`, `size`, `fill`,
#' or `fontface`), and are kept when the parts are redrawn (e.g., by
#' [place()]). `label` sets their text: text (one for all, or one for
#' each label chosen), or a function (or formula) given the text of the
#' chosen labels that are shown and returning their new text (e.g.,
#' `restyle(dg, "regression labels", label = replace_greek_text)`). A
#' `position` (along the path, from its start) takes the labels out of an
#' alignment from [align_labels()], which the labels of loadings have by
#' default. `NA`
#' keeps a label's text. The new text is kept when the diagram is redrawn,
#' but the layout does not make room for it; to have it do so, give the
#' function as `path_labels` in [ob_path_diagram()]. The text of a variable's
#' label can also be changed by choosing the variable (e.g.,
#' `restyle(dg, "visual", label = "Visual")`).
#'
#' The ends of paths and covariances can be set with `from` and `to` as
#' anchors of their nodes: a named point of the node, such as `"north"` or
#' `"northeast"`, or an angle, as a number of degrees, a [degree()],
#' [radian()], or [turn()], or a name such as `"left"`. Anchors are found
#' on the node whenever the part is rebuilt, so they follow the node when
#' it is moved with [place()]. (A point, such as `dg@observed["x1"]@north`,
#' can be given too, but stays where it is.) For a covariance, `from` is
#' the first variable of its `id` and `to` the second.
#'
#' Error nodes take `where`, the side of their variable they are on (a
#' number of degrees, an angle, or a name such as `"left"`; `NA` returns
#' them to the outer side), and `sep` (between edges) or `spacing` (between
#' centers), their distance from it (e.g., `restyle(dg, "e_x1", where =
#' "left", sep = 1)`). The residual variance beside each one moves with it,
#' and both are kept when the diagram is redrawn (e.g., by [place()]).
#' @param x a diagram made by [ob_path_diagram()] or [ob_graph()]
#' @param id which parts to change, as one of:
#'
#'   * their `id`s, in lavaan syntax (e.g., `"visual =~ x1"`, `"x4 ~ x1"`,
#'     `"visual ~~ visual"`, `"visual ~~ textual"`, or `"e_x1 -> x1"` for a
#'     path from an error node), as a character vector;
#'   * the names of variables (e.g., `"visual"`, `"x1"`, `"e_x1"` for an
#'     error node, or `"1_x1"` for an intercept triangle);
#'   * one or more of these keywords: `"paths"` (all loadings, regressions,
#'     and paths from error nodes and moderators), `"loadings"`,
#'     `"regressions"`, `"moderations"` (the arrows of moderators), `"error
#'     paths"`, `"intercepts"` (the paths from intercept triangles),
#'     `"variances"`, `"latent variances"`, `"observed variances"`,
#'     `"covariances"`; for variables, `"latent"`, `"observed"`, `"error
#'     nodes"`, `"intercept nodes"`, and `"nodes"` (all of them); and for
#'     labels, the label keywords below, or the label of one part, its `id`
#'     followed by `" label"` (e.g., `"visual =~ x1 label"`, `"visual
#'     label"`, or `"e_x1 label"` for the residual variance beside an error
#'     node). Keywords can be mixed with `id`s
#'     in a character vector. A variable named like a keyword (e.g.,
#'     `"latent"`) is changed with `@`;
#'   * a <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the `id`s
#'     of paths, variances, and covariances (not variables), such as
#'     `starts_with("speed =~")` (the loadings of `speed`),
#'     `ends_with("~~ x1")`, `contains("=~") & !starts_with("g =~")`, or
#'     `all_of(my_ids)`. Keywords cannot be used inside a selection;
#'   * parts chosen by their place in the model, with [indicators_of()],
#'     [loadings_of()], [paths_to()], [variances_of()], [labels_of()], and
#'     the other relationship selectors (e.g., `loadings_of("visual",
#'     primary = FALSE)`, or `indicators_of("visual") |> labels_of()`),
#'     alone or with names, ids, and keywords in `c()`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> new settings, passed to
#'   the function that makes each part, or set on the chosen variables
#' @param group in a path diagram with several groups, the names of the groups
#'   to change; `NULL` for all of them. There, the keywords `"equal"`,
#'   `"fixed"`, and `"free"` (and `"equal labels"`, and so on) choose
#'   parameters by how they differ across groups (see [ob_path_diagram()]).
#' @returns the diagram, with the chosen parts rebuilt
#' @seealso [ob_path_diagram()]
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' visual ~~ textual
#' "
#' dg <- ob_path_diagram(model)
#'
#' # taller variance loops on the latent variables
#' dg <- restyle(dg, "latent variances", looseness = 2)
#'
#' # the loadings of textual, with a tidyselect helper
#' dg <- restyle(dg, starts_with("textual =~"), color = "firebrick")
#'
#' # the indicators of visual, chosen by their place in the model
#' dg <- restyle(dg, indicators_of("visual"), fill = "#FFF2E8")
#'
#' # one loading, by its id, which ends at the north anchor of x1, and a
#' # covariance that leaves visual at 30 degrees
#' dg <- restyle(dg, "visual =~ x1", to = "north", linewidth = 1)
#' dg <- restyle(dg, "visual ~~ textual", from = degree(30))
#'
#' # variables: a fill for each latent variable, and a new label
#' dg <- restyle(dg, "latent", fill = c("#DEEFEC", "#FFF2E8"))
#' dg <- restyle(dg, "visual", label = "Visual")
#'
#' # labels: bold names
#' dg <- restyle(dg, "latent labels", fontface = "bold")
#' ggdiagram(font_size = 14) + dg
restyle <- function(x, id, ..., group = NULL) {
  is_graph <- S7::S7_inherits(x, ob_graph)
  if (!is_graph && !S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram} or {.fn ob_graph}, not {.obj_type_friendly {x}}."
    )
  }
  settings <- rlang::list2(...)
  if (length(settings) > 0 && (is.null(names(settings)) || any(!nzchar(names(settings))))) {
    cli::cli_abort("Every setting in {.arg ...} must be named (e.g., {.code looseness = 2}).")
  }
  # colors made with class_color() are vectors of colors too, one for each
  # chosen part
  settings <- lapply(settings, \(v) {
    if (S7::S7_inherits(v, class_color)) c(v@color) else v
  })
  call <- rlang::current_env()
  id <- rlang::enquo(id)
  if (is_graph) {
    if (!is.null(group)) {
      cli::cli_abort("{.arg group} is only for diagrams made by {.fn ob_path_diagram}.")
    }
    return(graph_restyle(x, id, settings, call = call))
  }
  path_in_groups(x, group = group, call = call, f = \(x) {
    chosen <- path_select(x, id, nodes = TRUE, call = call)
    path_deferred(x, \(x) path_restyle_chosen(x, chosen, settings, call = call), call = call)
  })
}

#' Restyle parts already chosen (ids as path_select() gives them).
#' `style` holds settings from a style (in restyle_each()), each applied
#' only to the parts that take it; `settings` override them and are applied
#' to every chosen part.
#' @keywords internal
#' @noRd
path_restyle_chosen <- function(x, chosen, settings, style = list(), call = rlang::caller_env()) {
  settings <- path_present_settings(settings, chosen)
  style <- style[setdiff(names(style), names(settings))]
  with_style <- function(takes) c(style[intersect(names(style), takes)], settings)
  is_label <- startsWith(chosen, path_label_mark) |
    startsWith(chosen, path_error_label_mark)
  if (any(is_label)) {
    x <- path_restyle_labels(
      x, chosen[is_label],
      with_style(S7::prop_names(ob_label("a"))),
      call = call
    )
  }
  chosen <- chosen[!is_label]
  node_ids <- path_node_ids(x)
  is_node <- chosen %in% unlist(node_ids, use.names = FALSE)
  if (any(is_node) && length(style) == 0) {
    x <- path_restyle_nodes(x, chosen[is_node], settings, call = call)
  } else if (any(is_node)) {
    for (part in names(node_ids)) {
      k <- chosen[is_node & chosen %in% node_ids[[part]]]
      if (length(k) > 0) {
        takes <- S7::prop_names(S7::prop(x, part))
        x <- path_restyle_nodes(x, k, with_style(takes), call = call)
      }
    }
  }
  connectors <- chosen[!is_node]
  if (length(style) > 0 && length(connectors) > 0) {
    # connectors grouped by the style properties they take
    takes <- lapply(connectors, \(i) {
      o <- path_connector_object(x, i)
      if (is.null(o)) style_prop_names else intersect(style_prop_names, S7::prop_names(o))
    })
    key <- vapply(takes, \(t) paste(sort(intersect(t, names(style))), collapse = ","), character(1))
    for (g in unique(key)) {
      x <- path_restyle_chosen(
        x, connectors[key == g],
        with_style(takes[[match(g, key)]]),
        call = call
      )
    }
    return(x)
  }
  if (length(connectors) == 0) {
    return(x)
  }
  # one value for each chosen connector gives each its own, in the order
  # they were chosen; anything else goes to each whole
  n <- length(connectors)
  each <- path_each_part(settings, n)
  for (i in seq_len(n)) {
    s <- settings
    s[each] <- lapply(settings[each], \(v) v[[i]])
    x@recipes[[connectors[i]]]$settings[names(s)] <- s
  }
  path_rebuild(x, connectors)
}

#' Restyle a path diagram once for each item
#'
#' Calls [restyle()] once for each item of `.over`, with `.x` standing for
#' the item (and `.y` for its id or name) in `id` and in the settings, so
#' that one call styles many groups of parts, each its own way (e.g., each
#' factor's loadings in the factor's color).
#'
#' `.over` can be:
#'
#' * parts of the diagram, chosen as in [restyle()]: names, ids,
#'   keywords such as `"latent"`, or relationship selectors such as
#'   `indicators_of("visual")`. `.x` is one node (e.g., an [`ob_circle`] with
#'   its `id` and `fill`) or connector, as the diagram has it at this step,
#'   and `.y` its id.
#' * an [ob_style()] with an `id` for each style. `.x` is one style and
#'   `.y` its id. Its properties are set on the parts chosen, each only on
#'   the parts that take it (e.g., `fill` on nodes but not on paths);
#'   settings in `...` override them.
#' * a [class_color()] with ids, or another object with ids. `.x` is one of
#'   them, and `.y` its id.
#' * a named vector (e.g., `c(visual = "red", speed = "blue")`). `.x` is
#'   one value and `.y` its name.
#'
#' When the items are connectors (e.g., `.over = "covariances"`), `.from`
#' and `.to` are the nodes each joins, as the diagram has them at this
#' step: the node a path starts at and the one it points to, a
#' covariance's two variables in the order of its id, or a variance's node
#' twice. For other items they are `NULL`. So
#' `restyle_each(dg, "covariances", gradient = c(.from@color, .to@color))`
#' fades each covariance from the color of one variable to the other's.
#'
#' Relationship selectors take a node as well as a name, so
#' `loadings_of(.x)` is the loadings of the node `.x`.
#' @param x a diagram made by [ob_path_diagram()]
#' @param .over the items, as described above
#' @param id the parts to restyle for each item, written as in [restyle()]
#'   and using `.x`, `.y`, `.from`, and `.to` (e.g., `loadings_of(.x)`). Not given, the part
#'   (or name) `.y` itself.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> settings, as in
#'   [restyle()], using `.x`, `.y`, `.from`, and `.to` (e.g., `color =
#'   .x@fill`)
#' @param group in a diagram with several groups, the names of the groups to
#'   change; `NULL` for all of them. In each group, `.x`, `.from`, and `.to`
#'   are the parts of its own diagram.
#' @returns the diagram, with the chosen parts rebuilt
#' @seealso [restyle()], [path_selectors], and the
#'   [Path Diagrams from lavaan Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html)
#'   article, which restyles with styles that have ids and with the labels of
#'   each factor's loadings
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' "
#' fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#'
#' # each factor and its loadings in the factor's color, and each covariance
#' # fading from one factor's color to the other's
#' factor_colors <- c(visual = "#A41E35", textual = "#AD7422")
#' dg <- ob_path_diagram(fit) |>
#'   restyle_each(factor_colors, c(.y, loadings_of(.y)), color = .x) |>
#'   restyle_each("covariances", gradient = c(.from@color, .to@color))
#' ggdiagram(font_size = 14) + dg
restyle_each <- function(x, .over, id, ..., group = NULL) {
  call <- rlang::current_env()
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  over_quo <- rlang::enquo(.over)
  id_quo <- rlang::enquo(id)
  dots <- rlang::enquos(...)
  if (length(dots) > 0 && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    cli::cli_abort("Every setting in {.arg ...} must be named (e.g., {.code color = .x}).", call = call)
  }
  # connectors are rebuilt once, after every item (path_deferred())
  path_in_groups(x, group = group, call = call, f = \(x) path_deferred(x, \(x) {
    items <- path_each_items(x, over_quo, call = call)
    for (i in seq_along(items$x)) {
      item <- items$x[[i]]
      y <- items$y[[i]]
      # the nodes a connector joins, as the diagram has them now
      ends <- if (is.character(y) && y %in% names(x@recipes)) path_connector_ends(x, y) else list(NULL, NULL)
      pronouns <- list(.x = item, .y = y, .from = ends[[1]], .to = ends[[2]])
      ids <- if (rlang::quo_is_missing(id_quo)) {
        if (is.null(y) || !is.character(y)) {
          cli::cli_abort(
            c(
              "{.arg id} must be given when the items of {.arg .over} have no ids or names.",
              i = "Name the items (e.g., {.code c(visual = \"red\")}), or give {.arg id} (e.g., {.code loadings_of(.x)})."
            ),
            call = call
          )
        }
        y
      } else {
        mask <- c(pronouns, list(all_of = function(x) x), path_selector_mask(path_known$base %||% x))
        v <- tryCatch(rlang::eval_tidy(id_quo, data = mask), error = function(e) e)
        if (inherits(v, "error")) {
          cli::cli_abort(
            "{.arg id} could not be evaluated for item {i} of {.arg .over}.",
            parent = v,
            call = call
          )
        }
        v
      }
      chosen <- path_select(x, rlang::quo(!!ids), nodes = TRUE, call = call)
      settings <- lapply(dots, \(q) rlang::eval_tidy(q, data = pronouns))
      settings <- lapply(settings, \(v) {
        if (S7::S7_inherits(v, class_color)) c(v@color) else v
      })
      style <- if (S7::S7_inherits(item, ob_style)) {
        st <- get_non_empty_props(item)
        st[setdiff(names(st), "id")]
      } else {
        list()
      }
      x <- path_restyle_chosen(x, chosen, settings, style = style, call = call)
    }
    x
  }, call = call))
}

#' The items of restyle_each()'s `.over`, as a list of `x` (the items) and
#' `y` (their ids or names)
#' @keywords internal
#' @noRd
path_each_items <- function(x, quo, call) {
  value <- path_eval_names(quo, path_known$base %||% x)
  if (is.null(value) || (is.character(value) && is.null(names(value)) && !S7::S7_inherits(value))) {
    chosen <- path_select(x, quo, nodes = TRUE, call = call)
    is_label <- startsWith(chosen, path_label_mark) |
      startsWith(chosen, path_error_label_mark)
    if (any(is_label)) {
      cli::cli_abort(
        c(
          "{.arg .over} must choose variables or connectors, not labels.",
          i = "Choose the parts, and their labels in {.arg id} (e.g., {.code labels_of(.x)})."
        ),
        call = call
      )
    }
    node_ids <- path_node_ids(x)
    items <- lapply(chosen, \(i) {
      part <- names(node_ids)[vapply(node_ids, \(n) i %in% n, logical(1))]
      if (length(part) > 0) S7::prop(x, part[1])[i] else path_connector_object(x, i)
    })
    return(list(x = items, y = as.list(chosen)))
  }
  if (S7::S7_inherits(value, ob_style)) {
    return(list(x = style_unbind(value), y = as.list(value@id)))
  }
  if (S7::S7_inherits(value, class_color)) {
    n <- length(c(value@color))
    ids <- if (length(value@id) == n) value@id else NULL
    return(list(x = lapply(seq_len(n), \(i) value[i]), y = if (is.null(ids)) as.list(rep(list(NULL), n)) else as.list(ids)))
  }
  if (S7::S7_inherits(value) && S7::prop_exists(value, "id")) {
    parts <- unbind(value)
    return(list(x = parts, y = lapply(parts, \(p) p@id)))
  }
  if (is.atomic(value) || is.list(value)) {
    nm <- names(value)
    return(list(
      x = as.list(value),
      y = if (is.null(nm)) rep(list(NULL), length(value)) else as.list(nm)
    ))
  }
  cli::cli_abort(
    "{.arg .over} must be parts of the diagram, an {.fn ob_style}, a {.fn class_color}, or a vector, not {.obj_type_friendly {value}}.",
    call = call
  )
}

#' The nodes at the two ends of connector `id`: for a path, the node it
#' starts at and the one it points to (an error node or intercept triangle
#' for their paths); for a variance, the same node twice; for a
#' covariance, its two variables in the order of its id
#' @keywords internal
#' @noRd
path_connector_ends <- function(x, id) {
  r <- x@recipes[[id]]
  vars <- r$vars
  ends <- switch(
    r$role,
    error = c(paste0("e_", vars[1]), vars[1]),
    intercept = c(paste0("1_", vars[1]), vars[1]),
    variance = c(vars[1], vars[1]),
    c(vars[1], vars[length(vars)])
  )
  node_ids <- path_node_ids(x)
  lapply(ends, \(v) {
    part <- names(node_ids)[vapply(node_ids, \(n) v %in% n, logical(1))]
    if (length(part) == 0) NULL else S7::prop(x, part[1])[v]
  })
}

#' The connector (path, variance, or covariance) with id `i`, or NULL
#' @keywords internal
#' @noRd
path_connector_object <- function(x, i) {
  for (part in c("paths", "variances", "covariances")) {
    # (a list of shapes, when some of them are arcs)
    for (o in path_objects(S7::prop(x, part))) {
      if (i %in% o@id) {
        return(o[i])
      }
    }
  }
  NULL
}

# Settings whose value for one object is itself a vector or list (e.g., a
# gradient is two or more colors), so that only a list gives one value for
# each of several parts
path_list_settings <- c(
  "gradient", "shade", "pattern", "shadow", "mark", "label.margin", "label.padding"
)

#' Which settings of restyle() give each of `n` chosen parts its own value
#'
#' A setting does when it has one value for each part: a vector or a list
#' of length `n` (not a matrix, data frame, or other object). For settings
#' whose value for one part is already a vector (`path_list_settings`, such
#' as `gradient`), only a list does, so that `gradient = c("red", "blue")`
#' is one gradient for all.
#' @returns a logical vector, one for each setting
#' @keywords internal
#' @noRd
path_each_part <- function(settings, n) {
  vapply(
    names(settings),
    \(nm) {
      v <- settings[[nm]]
      if (n <= 1 || length(v) != n || !is.null(dim(v)) || is.object(v)) {
        return(FALSE)
      }
      if (nm %in% path_list_settings) is.list(v) else is.atomic(v) || is.list(v)
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

# Label keywords of restyle() stand for the ids of the labelled parts with
# these marks in front, so that they are not taken for the parts themselves
path_label_mark <- "<label>"
# chooses the label of one part, after its id (e.g., "F =~ a label")
path_one_label <- " label"
path_error_label_mark <- "<error label>"

#' Set properties of labels chosen with restyle()
#'
#' Labels of variables and error labels are set as `@` would set them.
#' Labels of paths, variances, and covariances are made again whenever
#' their connector is, so their settings are kept with the connector's
#' recipe and applied each time (path_rebuild()). A setting with one value
#' for each chosen label gives each its own, in the order chosen.
#' @param targets marked ids (`path_label_mark` or `path_error_label_mark`
#'   in front)
#' @keywords internal
#' @noRd
path_restyle_labels <- function(x, targets, settings, call = rlang::caller_env()) {
  text <- settings$label
  settings$label <- NULL
  if (!is.null(text)) {
    x <- path_relabel(x, targets, text, call = call)
  }
  if (length(settings) == 0) {
    return(x)
  }
  fixed <- intersect(names(settings), c("center", "id"))
  if (length(fixed) > 0) {
    cli::cli_abort(
      "{.arg {fixed}} cannot be set on labels with a label keyword.",
      call = call
    )
  }
  props <- S7::prop_names(ob_label("a"))
  unknown <- setdiff(names(settings), props)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg {unknown}} {?is not a property/are not properties} of labels.",
        i = "Labels ({.cls ob_label}) have properties such as {.arg color}, {.arg size}, {.arg fill}, and {.arg fontface}."
      ),
      call = call
    )
  }
  n <- length(targets)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!is.null(v) && !(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} labels chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  each <- path_each_part(settings, n)
  setting_for <- \(i) {
    s <- settings
    s[each] <- lapply(settings[each], \(v) v[i])
    s
  }
  node_parts <- path_node_ids(x)
  rebuild <- character(0)
  for (i in seq_len(n)) {
    s <- setting_for(i)
    if (startsWith(targets[i], path_error_label_mark)) {
      id <- substring(targets[i], nchar(path_error_label_mark) + 1)
      x@error_labels[id] <- path_set_label_props(x@error_labels[id], s, call)
      next
    }
    id <- substring(targets[i], nchar(path_label_mark) + 1)
    if (id %in% names(x@recipes)) {
      x@recipes[[id]]$label_settings[names(s)] <- s
      rebuild <- c(rebuild, id)
      # a position given here wins over an alignment of the path's label
      if ("position" %in% names(s)) {
        x@alignments <- Filter(
          \(a) length(a$ids) > 0,
          lapply(x@alignments, \(a) {
            a$ids <- setdiff(a$ids, id)
            a
          })
        )
      }
      next
    }
    part <- names(node_parts)[vapply(node_parts, \(ids) id %in% ids, logical(1))][1]
    node <- S7::prop(x, part)[id]
    if (S7::S7_inherits(node@label, ob_label)) {
      node@label <- path_set_label_props(node@label, s, call)
      S7::prop(x, part)[id] <- node
    }
  }
  if (length(rebuild) > 0) {
    x <- path_rebuild(x, unique(rebuild), call = call)
  }
  x
}

#' Set the text of chosen labels: `text` is text (length 1, or one for each
#' label), or a function (or formula) given the text of all chosen labels
#' that are shown, as `path_labels` is. `NA` keeps a label's text. The text
#' of a connector's label is kept in its recipe, and of an error label in
#' `@error_text`, so that it is kept when the diagram is redrawn.
#' @keywords internal
#' @noRd
path_relabel <- function(x, targets, text, call = rlang::caller_env()) {
  n <- length(targets)
  is_error <- startsWith(targets, path_error_label_mark)
  ids <- ifelse(
    is_error,
    substring(targets, nchar(path_error_label_mark) + 1),
    substring(targets, nchar(path_label_mark) + 1)
  )
  node_parts <- path_node_ids(x)
  node_part <- \(id) names(node_parts)[vapply(node_parts, \(v) id %in% v, logical(1))][1]
  recipe_text <- \(lb) {
    if (S7::S7_inherits(lb, ob_label)) lb@label else if (is.character(lb) && length(lb) == 1) lb else ""
  }
  current <- vapply(seq_len(n), \(i) {
    id <- ids[i]
    if (is_error[i]) {
      return(x@error_text[[substring(id, 3)]] %||% "")
    }
    if (id %in% names(x@recipes)) {
      return(recipe_text(x@recipes[[id]]$args$label))
    }
    node <- S7::prop(x, node_part(id))[id]
    if (S7::S7_inherits(node@label, ob_label)) node@label@label else ""
  }, character(1))
  if (is.function(text) || rlang::is_formula(text)) {
    new <- path_label_function(text, call = call, arg = "label")(current)
  } else {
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
  }
  rebuild <- character(0)
  errors_changed <- FALSE
  for (i in seq_len(n)) {
    id <- ids[i]
    if (identical(new[i], current[i])) {
      next
    }
    if (is_error[i]) {
      x@error_text[[substring(id, 3)]] <- new[i]
      errors_changed <- TRUE
    } else if (id %in% names(x@recipes)) {
      r <- x@recipes[[id]]
      lb <- r$args$label
      r$args$label <- if (S7::S7_inherits(lb, ob_label)) {
        lb@label <- new[i]
        lb
      } else if (r$role == "variance") {
        new[i]
      } else {
        path_label(new[i])
      }
      x@recipes[[id]] <- r
      rebuild <- c(rebuild, id)
    } else {
      part <- node_part(id)
      node <- S7::prop(x, part)[id]
      if (S7::S7_inherits(node@label, ob_label)) {
        node@label@label <- new[i]
      } else {
        node@label <- ob_label(new[i], center = node@center)
      }
      S7::prop(x, part)[id] <- node
    }
  }
  if (errors_changed) {
    x@error_labels <- path_error_labels(x)
  }
  if (length(rebuild) > 0) {
    x <- path_rebuild(x, unique(rebuild), call = call)
  }
  x
}

#' Set properties of a label, as `@` would, taking a plain `NA` as the type
#' of the property
#' @keywords internal
#' @noRd
path_set_label_props <- function(lbl, settings, call = rlang::caller_env()) {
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

#' The ids of the nodes of a path diagram, by the part they are in
#' @keywords internal
#' @noRd
path_node_ids <- function(x) {
  parts <- c("latent", "observed", "errors", "intercepts")
  ids <- lapply(parts, \(part) {
    o <- S7::prop(x, part)
    if (is.null(o)) character(0) else o@id
  })
  stats::setNames(ids, parts)
}

#' Set the side (`where`) and distance (`sep` between edges, or `spacing`
#' between centers) of error nodes chosen with restyle(), and draw them and
#' what is attached to their variables again.
#' `where = NA` returns a node to its variable's outer side.
#' @keywords internal
#' @noRd
path_restyle_error_place <- function(x, ids, settings, call = rlang::caller_env()) {
  errors <- path_node_ids(x)$errors
  others <- setdiff(ids, errors)
  if (length(others) > 0) {
    cli::cli_abort(
      c(
        "{.arg {names(settings)}} can be set only on error nodes, not on {.val {others}}.",
        i = "Variables are moved with {.fn place} or {.fn nudge}; the side of a variance is set by choosing the variance (e.g., {.val {paste(others[1], \"~~\", others[1])}})."
      ),
      call = call
    )
  }
  n <- length(ids)
  vars <- substring(ids, 3)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} error nodes chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  if (!is.null(settings$sep)) {
    sep <- settings$sep
    if (!is.numeric(sep) || anyNA(sep) || any(!is.finite(sep)) || any(sep < 0)) {
      cli::cli_abort(
        "{.arg sep} must be numbers of at least 0, not {.obj_type_friendly {sep}}.",
        call = call
      )
    }
    x@error_sep[vars] <- rep_len(sep, n)
    x@error_spacing[vars] <- NA_real_
  }
  if (!is.null(settings$spacing)) {
    if (!is.null(settings$sep)) {
      cli::cli_abort(
        "Give {.arg sep} (between edges) or {.arg spacing} (between centers), not both.",
        call = call
      )
    }
    spacing <- settings$spacing
    if (!is.numeric(spacing) || anyNA(spacing) || any(!is.finite(spacing)) || any(spacing < 0)) {
      cli::cli_abort(
        "{.arg spacing} must be numbers of at least 0, not {.obj_type_friendly {spacing}}.",
        call = call
      )
    }
    x@error_spacing[vars] <- rep_len(spacing, n)
  }
  if ("where" %in% names(settings)) {
    where <- settings$where
    # NA returns a node to the outer side
    reset <- if (S7::S7_inherits(where, ob_angle)) {
      rep(FALSE, n)
    } else {
      rep_len(is.na(where), n)
    }
    deg <- rep(NA_real_, n)
    if (any(!reset)) {
      given <- if (S7::S7_inherits(where, ob_angle)) where else where[!is.na(where)]
      deg_given <- tryCatch(
        degree(given)@degree,
        error = function(e) {
          cli::cli_abort(
            "{.arg where} must be angles, numbers (degrees), or named directions (e.g., {.val below}).",
            parent = e,
            call = call
          )
        }
      )
      deg[!reset] <- rep_len(deg_given, sum(!reset))
    }
    for (i in seq_len(n)) {
      x@error_where[[vars[i]]] <- if (reset[i]) NULL else deg[i]
    }
  }
  for (v in vars) {
    x@errors[paste0("e_", v)] <- path_place_error(x, v)
  }
  x@error_labels <- path_error_labels(x)
  attached <- names(x@recipes)[vapply(
    x@recipes,
    \(r) any(r$vars %in% vars),
    logical(1)
  )]
  if (length(attached) > 0) {
    x <- path_rebuild(x, attached)
  }
  x
}

#' Set properties of nodes chosen with restyle()
#'
#' Settings are set on the nodes as `@` would set them, so they must be
#' properties of the nodes. A setting with one value per chosen node gives
#' each its own, in the order they were chosen. Settings that are not style
#' properties (e.g., `radius`, `a`, `b`) can move the edges of the nodes, so
#' the connectors attached to them are redrawn.
#' @keywords internal
#' @noRd
path_restyle_nodes <- function(x, ids, settings, call = rlang::caller_env()) {
  if (length(settings) == 0) {
    return(x)
  }
  moving <- intersect(names(settings), c("center", "x", "y"))
  if (length(moving) > 0) {
    cli::cli_abort(
      c(
        "Variables are moved with {.fn place}, not {.fn restyle}.",
        i = "{.fn restyle} was given {.arg {moving}} for {.val {ids}}."
      ),
      call = call
    )
  }
  placing <- intersect(names(settings), c("where", "sep", "spacing"))
  if (length(placing) > 0) {
    x <- path_restyle_error_place(x, ids, settings[placing], call = call)
    settings <- settings[setdiff(names(settings), placing)]
    if (length(settings) == 0) {
      return(x)
    }
  }
  n <- length(ids)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!is.null(v) && !(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} variables chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  parts <- path_node_ids(x)
  for (part in names(parts)) {
    k <- which(ids %in% parts[[part]])
    if (length(k) == 0) {
      next
    }
    obj <- S7::prop(x, part)[ids[k]]
    for (nm in names(settings)) {
      if (!(nm %in% S7::prop_names(obj))) {
        cli::cli_abort(
          c(
            "{.arg {nm}} cannot be set on variables.",
            i = "{.cls {class(obj)[1]}} objects, such as {.val {ids[k][1]}}, have no {.arg {nm}} property.",
            i = "To change only paths, variances, or covariances, choose them alone."
          ),
          call = call
        )
      }
      v <- settings[[nm]]
      if (path_each_part(settings[nm], n)) {
        v <- v[k]
      }
      # a plain NA (e.g., `color = NA`) takes the type of the property, as
      # constructors allow
      if (is.logical(v) && length(v) > 0 && all(is.na(v))) {
        old <- S7::prop(obj, nm)
        if (is.character(old) || is.numeric(old)) {
          v <- methods::as(v, class(old)[1])
        }
      }
      obj <- tryCatch(
        {
          if (nm == "label" && !S7::S7_inherits(v, ob_label)) {
            # text replaces the text of the label, keeping its style
            if (S7::S7_inherits(obj@label, ob_label)) {
              obj@label@label <- as.character(v)
            } else {
              obj@label <- ob_label(as.character(v), center = obj@center)
            }
          } else {
            S7::prop(obj, nm) <- v
          }
          obj
        },
        error = function(e) {
          cli::cli_abort(
            "{.arg {nm}} could not be set on {.val {ids[k]}}.",
            parent = e,
            call = call
          )
        }
      )
    }
    S7::prop(x, part)[ids[k]] <- obj
  }
  # sizes and shapes move the edges of the nodes, so what is attached to
  # them is drawn again
  reshaped <- setdiff(names(settings), c(S7::prop_names(ob_style()), "label"))
  if (length(reshaped) > 0) {
    vars <- unique(sub("^(e|1)_", "", ids))
    attached <- names(x@recipes)[vapply(
      x@recipes,
      \(r) any(r$vars %in% vars),
      logical(1)
    )]
    if (length(attached) > 0) {
      x <- path_rebuild(x, attached)
    }
  }
  x
}

#' Remove parts of a path diagram
#'
#' Removes chosen paths, variances, or covariances from a diagram made by
#' [ob_path_diagram()], keeping everything else, including changes made with
#' [restyle()], [place()], and [align_labels()]. Removed parts stay removed
#' when nodes are moved later. Removing a path from an error node also
#' removes the error node and its label, and so does choosing the error
#' node (e.g., `errors_of("x1")`). Removing the residual variance
#' beside an error node (e.g., `"e_x1 label"`, `"error labels"`, or
#' `variances_of(errors_of("x1"))`) keeps the error node and its path. Covariances are redrawn, so that
#' they can use a side freed by a removed variance.
#'
#' To leave parts out from the start, leave them out of the model syntax
#' or the parameter table given to [ob_path_diagram()] (e.g., with
#' `residuals = "none"` for all variances).
#' @param x a diagram made by [ob_path_diagram()] or [ob_graph()] (where
#'   removing a node removes its arrows, too)
#' @param id which parts to remove, chosen as in [restyle()]: their `id`s
#'   (e.g., `"x1 ~~ x1"` or `"visual ~~ textual"`), keywords such as
#'   `"observed variances"`, `"covariances"`, or `"error labels"`,
#'   [path_selectors] (e.g., `covariances_of("visual")`), or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the `id`s
#' @param group in a diagram with several groups, the names of the groups to
#'   change; `NULL` for all of them
#' @returns the diagram, without the chosen parts
#' @seealso [restyle()] to change parts instead
#' @export
#' @examples
#' model <- "
#' visual  =~ .8*x1 + .7*x2 + .6*x3
#' textual =~ .9*x4 + .8*x5
#' visual ~~ .5*textual
#' "
#' dg <- ob_path_diagram(model)
#'
#' # one covariance and one variance, by their ids
#' dg <- omit(dg, c("visual ~~ textual", "x1 ~~ x1"))
#'
#' # all variances of the latent variables
#' dg <- omit(dg, "latent variances")
#' ggdiagram(font_size = 14) + dg
omit <- function(x, id, group = NULL) {
  if (S7::S7_inherits(x, ob_graph)) {
    if (!is.null(group)) {
      cli::cli_abort("{.arg group} is only for diagrams made by {.fn ob_path_diagram}.")
    }
    return(graph_omit(x, rlang::enquo(id), call = rlang::current_env()))
  }
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram} or {.fn ob_graph}, not {.obj_type_friendly {x}}."
    )
  }
  call <- rlang::current_env()
  id <- rlang::enquo(id)
  path_in_groups(x, group = group, removes = TRUE, call = call, f = \(x) {
    path_omit(x, path_select(x, id, omitting = TRUE, call = call))
  })
}

#' Remove parts already chosen (ids as path_select() gives them)
#' @keywords internal
#' @noRd
path_omit <- function(x, chosen) {
  # residual variances beside error nodes: the labels go, the nodes stay
  is_error_label <- startsWith(chosen, path_error_label_mark)
  if (any(is_error_label)) {
    gone <- substring(chosen[is_error_label], nchar(path_error_label_mark) + 3)
    x@error_text <- x@error_text[setdiff(names(x@error_text), gone)]
    x@error_labels <- path_error_labels(x)
    chosen <- chosen[!is_error_label]
  }
  # what is drawn on an error node goes with it
  gone <- unlist(lapply(x@recipes[chosen], \(r) if (r$role == "error") r$vars))
  chosen <- union(chosen, names(x@recipes)[vapply(
    x@recipes,
    \(r) isTRUE(r$on_error) && any(r$vars %in% gone),
    logical(1)
  )])
  # and an arrow that ends on a path goes with it
  chosen <- union(chosen, path_moderating(x, chosen))
  removed <- x@recipes[chosen]
  # a path beside one that is removed goes back to the middle
  alone <- setdiff(unlist(lapply(removed, \(r) path_way_back(x, r))), chosen)
  x@recipes <- x@recipes[setdiff(names(x@recipes), chosen)]
  for (part in c("paths", "variances", "covariances")) {
    objects <- path_objects(S7::prop(x, part))
    kept <- Filter(\(o) !(o@id %in% chosen), objects)
    S7::prop(x, part) <- path_bind(kept)
  }
  # error nodes of removed error paths
  gone <- unlist(lapply(removed, \(r) if (r$role == "error") r$vars))
  if (length(gone) > 0) {
    errors <- path_objects(x@errors)
    x@errors <- path_bind(
      Filter(\(o) !(o@id %in% paste0("e_", gone)), errors)
    )
    x@error_text <- x@error_text[setdiff(names(x@error_text), gone)]
    x@error_labels <- path_error_labels(x)
  }
  # triangles of removed intercepts
  gone <- unlist(lapply(removed, \(r) if (r$role == "intercept") r$vars))
  if (length(gone) > 0) {
    x@intercepts <- path_bind(Filter(
      \(o) !(o@id %in% paste0("1_", gone)),
      path_objects(x@intercepts)
    ))
  }
  # covariances may have sides freed by removed variances
  covariances <- names(x@recipes)[vapply(
    x@recipes,
    \(r) r$role == "covariance",
    logical(1)
  )]
  if (length(c(covariances, alone)) > 0) {
    path_rebuild(x, c(covariances, alone))
  } else {
    path_realign(x)
  }
}

#' Names given by a choice evaluated as an ordinary expression (a variable,
#' or a call such as `names(cols)` or `paste0("x", 1:3)`), or `NULL` when it
#' cannot be evaluated outside a selection (e.g., `starts_with("x")`).
#' `all_of()` gives its names, as it does in a selection, and the
#' relationship selectors (e.g., `indicators_of()`) give the names and ids
#' of diagram `x`; their errors are passed on.
#' @keywords internal
#' @noRd
path_eval_names <- function(quo, x = NULL) {
  mask <- list(all_of = function(x) x)
  if (!is.null(x)) {
    mask <- c(mask, path_selector_mask(x))
  }
  value <- tryCatch(
    rlang::eval_tidy(quo, data = mask),
    error = function(e) e
  )
  if (inherits(value, "ggdiagram_selector_error")) {
    rlang::cnd_signal(value)
  }
  if (inherits(value, "error")) NULL else value
}

# relationship selectors ----

#' Choose parts of a path diagram by how they are related in the model
#'
#' @description
#' These functions choose variables or connectors of a diagram made by
#' [ob_path_diagram()] by their place in the model, for the `id` of
#' [restyle()], [omit()], [align_labels()], and (the variable selectors)
#' [place()], [nudge()], and [arrange_indicators()]. They work only there,
#' where the diagram is known, and can be combined with names, ids, and
#' keywords in `c()` (e.g., `c(indicators_of("visual"), "visual")`).
#'
#' Variables:
#'
#' * `indicators_of(x)`: the indicators of latent variables `x`.
#' * `factors_of(x)`: the latent variables that indicators `x` load on.
#' * `predictors_of(x)`: the variables with a regression path to `x`.
#' * `outcomes_of(x)`: the variables with a regression path from `x`.
#'
#' Connectors:
#'
#' * `loadings_of(x)`: the loadings of latent variables `x` (their own,
#'   not those of a higher-order factor onto them) and the loadings onto
#'   indicators `x`. `paths_to()` chooses the loadings onto a latent
#'   variable.
#' * `paths_to(x)`, `paths_from(x)`: the loadings, regressions, and paths
#'   from error nodes that point to or start at `x`. The arrows of a
#'   moderator `x` start at it, but point to a path, not to a variable.
#' * `covariances_of(x)`: the covariances of `x` (not their variances).
#' * `variances_of(x)`: the variances of `x`. `residual = TRUE` chooses
#'   residual variances only (of variables with predictors: indicators and
#'   outcomes), and `residual = FALSE` the variances of the others.
#'
#' Error nodes (with `residuals = "error"` in [ob_path_diagram()]):
#'
#' * `errors_of(x)`: the error nodes of `x` (e.g., `"e_x1"`).
#'
#' An error node stands for its variable's residual, and every selector
#' takes error nodes as well as variables:
#'
#' * `paths_from(errors_of(x))`: the paths from the error nodes to `x`
#'   (`paths_to(x)` chooses them too, with the other paths to `x`).
#' * `variances_of(errors_of(x))`: the residual variances of `x`, which are
#'   drawn as labels beside the error nodes. `labels_of()` of these, and
#'   `labels_of(errors_of(x))`, choose the same labels. In [omit()], they
#'   are removed and the error nodes kept.
#' * `covariances_of(errors_of(x))`: the covariances of `x` (residual
#'   covariances, when `x` has predictors).
#' * `errors_of(errors_of(x))`: the error nodes themselves. In [omit()], an
#'   error node is removed with its path.
#' * `indicators_of()`, `factors_of()`, `predictors_of()`, `outcomes_of()`,
#'   `loadings_of()`, and `paths_to()` choose nothing for an error node.
#'
#' Labels (in [restyle()] only):
#'
#' * `labels_of(x)`: the labels of the variables, connectors, or error
#'   nodes `x`, as other selectors give them (e.g.,
#'   `labels_of(loadings_of("visual"))`). It is the same as adding
#'   `" label"` to each.
#'
#' Instead of names, any selector takes the keywords `"latent"`,
#' `"observed"`, `"error nodes"`, and `"nodes"` (e.g.,
#' `errors_of("observed")`, or `labels_of("latent")`). `labels_of()` also
#' takes the other keywords of [restyle()] for parts (e.g.,
#' `labels_of("covariances")`, the same as `"covariance labels"`). As there,
#' a keyword wins over a variable with the same name.
#'
#' Selectors that give variables or error nodes can be given to any
#' selector (e.g., `indicators_of("visual") |> paths_to()`), and any
#' selector can be given to `labels_of()`.
#'
#' An indicator's primary loading is its largest standardized loading
#' (`std.all`, or `est` without standardized estimates; without estimates,
#' its first latent variable in the syntax), the same one that places it in
#' the layout. Its other loadings are cross-loadings. `primary = TRUE`
#' chooses primary loadings only, and `primary = FALSE` cross-loadings only.
#' @param x names of variables or error nodes in the diagram, the keywords
#'   `"latent"`, `"observed"`, `"error nodes"`, and `"nodes"` (variables and
#'   error nodes), or `NULL` (the default) for all variables. For
#'   `labels_of()`, names of variables, keywords, or ids of parts, which it
#'   needs.
#' @param primary `NULL` (the default) for all loadings, `TRUE` for primary
#'   loadings only, or `FALSE` for cross-loadings only
#' @param residual `NULL` (the default) for all variances, `TRUE` for
#'   residual variances only, or `FALSE` for the variances of variables
#'   without predictors only
#' @returns In the `id` of the functions above, the names of variables or
#'   the ids of connectors, in the order of the diagram. Elsewhere, an
#'   error.
#' @seealso [restyle()] for the other ways to choose parts
#' @name path_selectors
#' @examples
#' model <- "
#' visual =~ .8*x1 + .7*x2 + .3*x3
#' speed  =~ .6*x3 + .8*x4
#' "
#' dg <- ob_path_diagram(model)
#' dg <- restyle(dg, indicators_of("visual"), fill = "#DEEFEC")
#' # the cross-loading of x3 on whichever factor it loads on less
#' dg <- restyle(dg, loadings_of(primary = FALSE), linetype = "dashed")
#' # selectors chain: the labels of the loadings of speed
#' dg <- restyle(dg, loadings_of("speed") |> labels_of(), fontface = "bold")
#' ggdiagram(font_size = 14) + dg
#'
#' # the variances of the latent variables, without the residual variances:
#' # restyle(dg, variances_of(residual = FALSE), color = "gray50")
NULL

#' Abort when a relationship selector is used outside a diagram's `id`
#' @keywords internal
#' @noRd
path_selector_outside <- function(fn) {
  cli::cli_abort(
    c(
      "{.fn {fn}} must be used in the {.arg id} of a function that changes a path diagram.",
      i = "For example, {.code restyle(dg, {fn}(\"visual\"), color = \"red\")}."
    ),
    call = NULL
  )
}

#' @rdname path_selectors
#' @export
indicators_of <- function(x = NULL, primary = NULL) {
  path_selector_outside("indicators_of")
}

#' @rdname path_selectors
#' @export
factors_of <- function(x = NULL, primary = NULL) {
  path_selector_outside("factors_of")
}

#' @rdname path_selectors
#' @export
predictors_of <- function(x = NULL) {
  path_selector_outside("predictors_of")
}

#' @rdname path_selectors
#' @export
outcomes_of <- function(x = NULL) {
  path_selector_outside("outcomes_of")
}

#' @rdname path_selectors
#' @export
loadings_of <- function(x = NULL, primary = NULL) {
  path_selector_outside("loadings_of")
}

#' @rdname path_selectors
#' @export
paths_to <- function(x = NULL) {
  path_selector_outside("paths_to")
}

#' @rdname path_selectors
#' @export
paths_from <- function(x = NULL) {
  path_selector_outside("paths_from")
}

#' @rdname path_selectors
#' @export
covariances_of <- function(x = NULL) {
  path_selector_outside("covariances_of")
}

#' @rdname path_selectors
#' @export
variances_of <- function(x = NULL, residual = NULL) {
  path_selector_outside("variances_of")
}

#' @rdname path_selectors
#' @export
errors_of <- function(x = NULL) {
  path_selector_outside("errors_of")
}

#' @rdname path_selectors
#' @export
labels_of <- function(x) {
  path_selector_outside("labels_of")
}

#' The relationship selectors, bound to diagram `x`, for path_eval_names()
#'
#' Relations come from the model's parameter table (`x@data`), and only
#' variables and connectors that the diagram has (after [omit()]) are
#' chosen.
#' @keywords internal
#' @noRd
path_selector_mask <- function(x) {
  x_diagram <- x # the selectors have an argument `x` of their own
  error_nodes <- x@errors
  errors <- if (is.null(error_nodes)) character(0) else error_nodes@id
  error_lab <- if (is.null(x@error_labels)) character(0) else x@error_labels@id
  pt <- x@data
  vars <- x@layout$id
  # node keywords, as restyle() takes them (keywords win over names)
  node_keywords <- list(
    latent = vars[x@layout$type == "latent"],
    observed = vars[x@layout$type == "observed"],
    "error nodes" = errors,
    nodes = c(vars, errors)
  )
  expand_keywords <- function(v, keywords = node_keywords) {
    unique(unlist(lapply(v, \(i) {
      if (i %in% names(keywords)) keywords[[i]] else i
    }), use.names = FALSE))
  }
  recipes <- x@recipes
  role <- vapply(recipes, \(r) r$role, character(1))
  from <- vapply(recipes, \(r) {
    if (r$role == "error") NA_character_ else r$vars[1]
  }, character(1))
  to <- vapply(recipes, \(r) r$vars[length(r$vars)], character(1))
  first <- vapply(recipes, \(r) r$vars[1], character(1))
  ld <- pt[pt$op == "=~", , drop = FALSE]
  primary_of <- path_primary_parents(pt, unique(ld$rhs))
  is_primary <- unname(primary_of[ld$rhs]) == ld$lhs
  fail <- function(msg, fn) {
    cli::cli_abort(
      msg,
      class = "ggdiagram_selector_error",
      call = rlang::call2(fn),
      .envir = parent.frame()
    )
  }
  check <- function(v, fn) {
    if (is.null(v)) {
      return(vars)
    }
    # a node (e.g., `.x` in restyle_each()) stands for its variable
    if (S7::S7_inherits(v) && S7::prop_exists(v, "id")) {
      v <- v@id
    }
    if (!is.character(v) || anyNA(v)) {
      fail("{.arg x} must be names of variables, not {.obj_type_friendly {v}}.", fn)
    }
    v <- expand_keywords(v)
    # an error node (e.g., "e_x1") stands for its variable's residual
    bad <- setdiff(v, c(vars, errors))
    if (length(bad) > 0) {
      fail(
        c(
          "{.arg x} has {cli::qty(length(bad))} {?a name/names} the diagram does not have: {.val {bad}}.",
          i = "Its variables are {.val {vars}}.",
          i = if (length(errors) > 0) "Its error nodes are {.val {errors}}.",
          i = "Or use the keywords {.val {names(node_keywords)}}."
        ),
        fn
      )
    }
    v
  }
  # the variables among `v` (error nodes have no loadings or regressions)
  only_vars <- \(v) v[v %in% vars]
  # the variables whose error nodes are among `v`
  of_errors <- \(v) substring(v[v %in% errors], 3)
  check_primary <- function(primary, fn) {
    if (!is.null(primary) && !rlang::is_bool(primary)) {
      fail("{.arg primary} must be {.code NULL}, {.code TRUE}, or {.code FALSE}.", fn)
    }
    if (is.null(primary)) rep(TRUE, nrow(ld)) else is_primary == primary
  }
  in_diagram <- \(v) vars[vars %in% v]
  list(
    indicators_of = function(x = NULL, primary = NULL) {
      x <- only_vars(check(x, "indicators_of"))
      keep <- check_primary(primary, "indicators_of")
      in_diagram(ld$rhs[keep & ld$lhs %in% x])
    },
    factors_of = function(x = NULL, primary = NULL) {
      x <- only_vars(check(x, "factors_of"))
      keep <- check_primary(primary, "factors_of")
      in_diagram(ld$lhs[keep & ld$rhs %in% x])
    },
    predictors_of = function(x = NULL) {
      x <- only_vars(check(x, "predictors_of"))
      in_diagram(pt$rhs[pt$op == "~" & pt$lhs %in% x])
    },
    outcomes_of = function(x = NULL) {
      x <- only_vars(check(x, "outcomes_of"))
      in_diagram(pt$lhs[pt$op == "~" & pt$rhs %in% x])
    },
    loadings_of = function(x = NULL, primary = NULL) {
      x <- only_vars(check(x, "loadings_of"))
      keep <- check_primary(primary, "loadings_of")
      # a latent variable's own loadings; for others, the loadings onto them
      own <- x[x %in% ld$lhs]
      onto <- setdiff(x, own)
      ids <- paste(ld$lhs, "=~", ld$rhs)[keep & (ld$lhs %in% own | ld$rhs %in% onto)]
      names(recipes)[names(recipes) %in% ids & role == "loading"]
    },
    paths_to = function(x = NULL) {
      x <- only_vars(check(x, "paths_to"))
      directed <- role %in% c("loading", "regression", "error")
      names(recipes)[directed & to %in% x]
    },
    paths_from = function(x = NULL) {
      x <- check(x, "paths_from")
      directed <- role %in% c("loading", "regression", "moderation")
      # the path from an error node goes to its variable
      names(recipes)[
        (directed & from %in% x) | (role == "error" & to %in% of_errors(x))
      ]
    },
    covariances_of = function(x = NULL) {
      x <- check(x, "covariances_of")
      # residual covariances, for error nodes
      x <- c(only_vars(x), of_errors(x))
      names(recipes)[role == "covariance" & (first %in% x | to %in% x)]
    },
    variances_of = function(x = NULL, residual = NULL) {
      x <- check(x, "variances_of")
      if (!is.null(residual) && !rlang::is_bool(residual)) {
        fail("{.arg residual} must be {.code NULL}, {.code TRUE}, or {.code FALSE}.", "variances_of")
      }
      # a variable with predictors (an indicator, or an outcome) has a
      # residual variance
      has_residual <- to %in% c(ld$rhs, pt$lhs[pt$op == "~"])
      keep <- if (is.null(residual)) TRUE else has_residual == residual
      # the residual variance of an error node is the label beside it
      beside <- if (isFALSE(residual)) character(0) else x[x %in% error_lab]
      c(
        names(recipes)[role == "variance" & to %in% x & keep],
        if (length(beside) > 0) paste0(beside, path_one_label)
      )
    },
    errors_of = function(x = NULL) {
      x <- check(x, "errors_of")
      errors[errors %in% c(paste0("e_", x), x)]
    },
    labels_of = function(x) {
      # a node (e.g., `.x` in restyle_each()) stands for its variable
      if (!missing(x) && S7::S7_inherits(x) && S7::prop_exists(x, "id")) {
        x <- x@id
      }
      if (missing(x) || !is.character(x) || anyNA(x)) {
        fail(
          c(
            "{.arg x} must be names of variables or ids of parts, as other selectors give them.",
            i = "For example, {.code labels_of(indicators_of(\"visual\"))}."
          ),
          "labels_of"
        )
      }
      # the keywords of restyle(), also those of connectors
      node_ids <- path_node_ids(x_diagram)
      x <- expand_keywords(x, c(
        path_connector_keywords(x_diagram),
        list(
          latent = node_ids$latent,
          observed = node_ids$observed,
          "error nodes" = node_ids$errors,
          "intercept nodes" = node_ids$intercepts,
          nodes = unlist(node_ids, use.names = FALSE)
        )
      ))
      if (length(x) == 0) {
        return(character(0))
      }
      # ids that are labels already (e.g., from variances_of(errors_of()))
      is_label <- endsWith(x, path_one_label)
      x[!is_label] <- paste0(x[!is_label], path_one_label)
      x
    }
  )
}

#' The ids chosen by restyle()'s `id`: a character vector of ids and
#' keywords (given directly or in a variable), or a tidyselect selection of
#' the ids
#' @keywords internal
#' @noRd
path_select <- function(
  x,
  quo,
  nodes = FALSE,
  omitting = FALSE,
  call = rlang::caller_env()
) {
  # in one of several groups, parts are chosen from those of all the groups
  # (path_in_groups()), and those that the group does not have are left out
  base <- path_known$base
  if (is.null(base)) {
    return(path_select_parts(x, quo, nodes, omitting, call))
  }
  all <- path_select_parts(base, quo, nodes, omitting, call)
  chosen <- all[all %in% path_present(x)]
  if (length(chosen) < length(all)) {
    attr(chosen, "all") <- all
  }
  chosen
}

path_select_parts <- function(x, quo, nodes, omitting, call) {
  ids <- names(x@recipes)
  expr <- rlang::quo_get_expr(quo)
  if (rlang::quo_is_missing(quo)) {
    cli::cli_abort("{.arg id} must choose the parts to change.", call = call)
  }
  # character vectors, written out or in a variable, can hold keywords
  is_strings <- is.character(expr) ||
    (rlang::is_call(expr, "c") &&
      all(vapply(as.list(expr)[-1], is.character, logical(1))))
  if (is_strings) {
    return(path_restyle_ids(
      x,
      rlang::eval_tidy(quo),
      nodes = nodes,
      omitting = omitting,
      call = call
    ))
  }
  if (
    (rlang::is_symbol(expr) && !(rlang::as_string(expr) %in% ids)) ||
      rlang::is_call(expr)
  ) {
    value <- path_eval_names(quo, x)
    if (is.character(value)) {
      return(path_restyle_ids(
        x,
        value,
        nodes = nodes,
        omitting = omitting,
        call = call
      ))
    }
  }
  data <- rlang::set_names(as.list(ids), ids)
  chosen <- tryCatch(
    names(tidyselect::eval_select(quo, data, allow_rename = FALSE)),
    error = function(e) {
      cli::cli_abort(
        c(
          "{.arg id} could not choose parts of the diagram.",
          i = "Its ids are in lavaan syntax (e.g., {.val {ids[1]}}); keywords such as {.val latent variances} must be given as strings, outside a selection."
        ),
        parent = e,
        call = call
      )
    }
  )
  if (length(chosen) == 0) {
    cli::cli_abort(
      c(
        "{.arg id} chose no parts of the diagram.",
        i = "Its ids are in lavaan syntax (e.g., {.val {ids[1]}})."
      ),
      call = call
    )
  }
  chosen
}

#' The connectors that keywords stand for, in `id` and in `labels_of()`
#' @keywords internal
#' @noRd
path_connector_keywords <- function(x) {
  recipes <- x@recipes
  roles <- vapply(recipes, \(r) r$role, character(1))
  first_var <- vapply(recipes, \(r) r$vars[1], character(1))
  latent <- x@layout$id[x@layout$type == "latent"]
  list(
    paths = names(recipes)[roles %in% c("loading", "regression", "moderation", "error")],
    loadings = names(recipes)[roles == "loading"],
    regressions = names(recipes)[roles == "regression"],
    moderations = names(recipes)[roles == "moderation"],
    "error paths" = names(recipes)[roles == "error"],
    intercepts = names(recipes)[roles == "intercept"],
    variances = names(recipes)[roles == "variance"],
    "latent variances" = names(recipes)[roles == "variance" & first_var %in% latent],
    "observed variances" = names(recipes)[roles == "variance" & !(first_var %in% latent)],
    covariances = names(recipes)[roles == "covariance"]
  ) |>
    c(path_across_keywords(x))
}

#' The connectors of parameters held `"equal"` across groups, `"fixed"` in
#' all of them, or `"free"`, in a model with several groups
#' @keywords internal
#' @noRd
path_across_keywords <- function(x) {
  pt <- x@data
  if (is.null(pt$across)) {
    return(list())
  }
  ints <- attr(pt, "intercepts")
  id <- c(paste(pt$lhs, pt$op, pt$rhs), paste(ints$lhs, "~1", recycle0 = TRUE))
  across <- c(pt$across, ints$across)
  keys <- c("equal", "fixed", "free")
  lapply(stats::setNames(keys, keys), \(k) intersect(names(x@recipes), id[across == k]))
}

#' The ids that restyle() changes: ids as given, or the ids that keywords
#' stand for. With `nodes` (in restyle()), variables and labels can be
#' chosen too. With `omitting` (in omit()), the residual variances beside
#' error nodes can be chosen, and an error node stands for its path.
#' @keywords internal
#' @noRd
path_restyle_ids <- function(
  x,
  id,
  nodes = FALSE,
  omitting = FALSE,
  call = rlang::caller_env()
) {
  recipes <- x@recipes
  keywords <- path_connector_keywords(x)
  node_ids <- path_node_ids(x)
  label_ids <- character(0)
  all_nodes <- unlist(node_ids, use.names = FALSE)
  error_lab <- if (is.null(x@error_labels)) character(0) else x@error_labels@id
  if (omitting) {
    label_ids <- paste0(path_error_label_mark, error_lab, recycle0 = TRUE)
    keywords <- c(keywords, list("error labels" = label_ids))
  }
  if (nodes) {
    lab <- \(ids) paste0(path_label_mark, ids, recycle0 = TRUE)
    label_keywords <- list(
      "latent labels" = lab(node_ids$latent),
      "observed labels" = lab(node_ids$observed),
      "node labels" = lab(all_nodes),
      "path labels" = lab(keywords$paths),
      "loading labels" = lab(keywords$loadings),
      "regression labels" = lab(keywords$regressions),
      "moderation labels" = lab(keywords$moderations),
      "intercept labels" = lab(keywords$intercepts),
      "variance labels" = lab(keywords$variances),
      "covariance labels" = lab(keywords$covariances),
      "error labels" = paste0(path_error_label_mark, error_lab, recycle0 = TRUE)
    )
    for (k in intersect(c("equal", "fixed", "free"), names(keywords))) {
      # (with the residual variances beside error nodes)
      v <- substring(error_lab, 3)
      own <- x@data$across[match(paste(v, "~~", v), paste(x@data$lhs, x@data$op, x@data$rhs))]
      label_keywords[[paste(k, "labels")]] <- c(
        lab(keywords[[k]]),
        paste0(path_error_label_mark, error_lab[own %in% k], recycle0 = TRUE)
      )
    }
    label_ids <- unique(unlist(label_keywords, use.names = FALSE))
    keywords <- c(keywords, list(
      latent = node_ids$latent,
      observed = node_ids$observed,
      "error nodes" = node_ids$errors,
      "intercept nodes" = node_ids$intercepts,
      nodes = all_nodes
    ), label_keywords)
  }
  # the label of one part: its id, then " label" (e.g., "F =~ a label")
  one_label <- function(i) {
    if (!(nodes || omitting) || !endsWith(i, path_one_label)) {
      return(i)
    }
    part <- substr(i, 1, nchar(i) - nchar(path_one_label))
    if (part %in% error_lab) {
      paste0(path_error_label_mark, part)
    } else if (nodes && part %in% c(names(recipes), all_nodes)) {
      paste0(path_label_mark, part)
    } else {
      i
    }
  }
  out <- unlist(lapply(id, \(i) {
    if (i %in% names(keywords)) keywords[[i]] else one_label(i)
  }), use.names = FALSE) %||%
    character(0)
  # removing an error node removes its path (and so the node)
  if (omitting) {
    is_error <- out %in% node_ids$errors
    out[is_error] <- paste0(out[is_error], " -> ", substring(out[is_error], 3))
  }
  known <- names(recipes)
  if (nodes) {
    known <- c(known, all_nodes)
  }
  known <- c(known, label_ids)
  unknown <- setdiff(out, known)
  is_variable <- unknown %in% unlist(node_ids, use.names = FALSE)
  if (any(is_variable)) {
    cli::cli_abort(
      c(
        "{.arg id} chose {cli::qty(sum(is_variable))} {?a variable/variables}, {.val {unknown[is_variable]}}, but only paths, variances, and covariances can be chosen here.",
        i = "Change variables with {.fn restyle} or {.code @}, and move them with {.fn place}."
      ),
      call = call
    )
  }
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg id} has {cli::qty(length(unknown))} {?an id/ids} the diagram does not have: {.val {unknown}}.",
        i = if (nodes) {
          "Paths, variances, and covariances have ids in lavaan syntax (e.g., {.val {names(recipes)[1]}}), and variables have their names (e.g., {.val {unlist(node_ids)[1]}}); the label of one is chosen with its id and {.val {path_one_label}} (e.g., {.val {paste0(names(recipes)[1], path_one_label)}}); keywords are {.val {names(keywords)}}."
        } else {
          "Its ids are in lavaan syntax (e.g., {.val {names(recipes)[1]}}); keywords are {.val {names(keywords)}}."
        }
      ),
      call = call
    )
  }
  unique(out)
}

# place ----

#' Move variables in a path diagram
#'
#' @description
#' `place(x, id, from = , where = , sep = )` moves the nodes named `id` in a
#' diagram made by [ob_path_diagram()] next to `from`, as [place()] does for
#' any shape, and redraws everything attached to them: their paths,
#' variances, covariances, and error nodes. Their variances turn to point
#' away from the variables they are connected to. Settings given with
#' [restyle()] are kept.
#'
#' Give the names of the variables unnamed after the diagram, and name
#' `from` (e.g., `place(dg, "x2", from = "visual", where = "left", sep =
#' 2)`). Several variables can be moved at once, each beside its own `from`
#' (e.g., `place(dg, c("i", "s"), from = bind(c(box1, box2)), where =
#' "above")`); `from`, `where`, and `sep` can have one value for all or one
#' for each. Moving them at once is faster than one at a time, because what
#' is attached to them is drawn once, from where they all end up. Names in
#' `from` refer to where the variables are before any of them moves. So does
#' a function (or formula) of the diagram given as `from`, which lets a
#' chain of steps refer to where earlier steps put things without naming the
#' diagram in between (e.g., `from = ~ midpoint(.x@latent["F1"],
#' .x@latent["F2"])`).
#'
#' `with` carries other variables along, moved as far as the variable they
#' go with, so that a group keeps its shape (e.g., `place(dg, "eta_1", from
#' = "xi_1", where = "right", sep = 5, with = "indicators")` moves `eta_1`
#' with its indicators). `nudge(dg, x, y, id = , with = )` moves variables
#' by a distance (`x` and `y`, or an [ob_point()]); without `id`, it moves
#' them all. To put a latent variable's indicators in a row on one side of
#' it, use [arrange_indicators()].
#' @param x a diagram made by [ob_path_diagram()]
#' @param from the name of another variable in the diagram, or any shape or
#'   point to place `id` beside; or one of them for each variable moved
#'   (names in a character vector, shapes or points combined with [bind()]);
#'   or a function (or formula, as in [rlang::as_function()]) of the diagram,
#'   before the variables move, that returns one of these (e.g., `from = ~
#'   midpoint(.x@latent["F1"], .x@latent["F2"])`), so that a chain of steps
#'   can refer to where earlier steps put things
#' @param where direction from `from`: numeric (degrees), an angle, or a
#'   named direction (e.g., `"left"`, `"above"`, `"northwest"`); one for
#'   all, or one for each variable moved
#' @param sep distance between the edges of `from` and the moved node; one
#'   for all, or one for each variable moved
#' @param ... the variables to move (`id`): their names, the keywords
#'   `"latent"` and `"observed"`, or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the names of
#'   variables (e.g., `starts_with("x")`, `c(x1, x2)`). Names given in order
#'   keep it, which matters when `from`, `where`, or `sep` has one value for
#'   each; helpers such as `starts_with()` and the keywords follow the order
#'   of the diagram.
#' @param with variables to carry along, moved as far as the variable they go
#'   with: `"indicators"` for the indicators of each latent variable moved,
#'   the names of variables (when one is moved), or a list with the names
#'   for each variable moved. A variable that is itself moved is not
#'   carried.
#' @param object (in `nudge()`) a diagram made by [ob_path_diagram()]
#' @param y (in `nudge()`) distance up; `x` (in `nudge()`) is the distance
#'   to the right, or an [ob_point()] for both; one for all, or one for each
#'   variable in `id`
#' @param id (in `nudge()`) the variables to move, chosen as in `...` for
#'   `place()`; all of them if `NULL`
#' @returns the diagram, with the variables moved
#' @usage
#' ## S7 method for class <ob_path_diagram>
#' \special{place(x, from, where = "right", sep = 1, ..., with = NULL)}
#'
#' ## S7 method for class <ob_path_diagram>
#' \special{nudge(object, x, y, ..., id = NULL, with = NULL)}
#' @name place_path_diagram
#' @seealso [ob_path_diagram()], [restyle()], and the
#'   [Path Diagrams from lavaan Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html)
#'   article, which moves several variables at once and chooses them with a
#'   selection
#' @examples
#' model <- "
#' visual =~ .8*x1 + .7*x2 + .6*x3
#' "
#'
#' # put the indicators of visual in a column to its left: x2 first, then x1
#' # and x3 above and below it (`from` as a formula of the diagram, `.x`,
#' # refers to where the earlier step put x2)
#' dg <- ob_path_diagram(model) |>
#'   place("x2", from = "visual", where = "left", sep = 2) |>
#'   place(c("x1", "x3"), from = ~ .x@observed["x2"],
#'         where = c("above", "below"), sep = 0.1)
#' ggdiagram(font_size = 14) + dg
#'
#' # nudge() moves variables by a distance; `with = "indicators"` carries
#' # each latent variable's indicators along, e.g.,
#' # nudge(dg, y = -2, id = "visual", with = "indicators")
NULL

S7::method(
  place,
  list(ob_path_diagram, S7::class_any)
) <- function(x, from, where = "right", sep = 1, ..., with = NULL) {
  call <- rlang::caller_env()
  lay <- x@layout
  where_q <- rlang::enquo(where)
  sep_q <- rlang::enquo(sep)
  dots <- rlang::enquos(...)
  unnamed <- if (is.null(names(dots))) seq_along(dots) else which(!nzchar(names(dots)))
  # Whether an argument holds the variables to move rather than its own
  # value: a variable's bare name, a selection (which cannot be evaluated
  # outside one), or strings; strings in `where` that are all directions
  # are a direction, so that a misspelled name gets the error that lists
  # the variables.
  method_env <- environment()
  holds_ids <- function(q, directions) {
    expr <- rlang::quo_get_expr(q)
    if (rlang::is_symbol(expr) && rlang::as_string(expr) %in% lay$id) {
      return(TRUE)
    }
    v <- tryCatch(rlang::eval_tidy(q), error = function(e) e)
    if (inherits(v, "error")) {
      # A selection in `where` or `sep` cannot be evaluated outside one.
      # S7 passes the method its arguments as promises inside its call, and
      # the backtrace rlang records with an error reads that call, which
      # would evaluate the selection and replace the error. Errors from here
      # on are raised without a backtrace.
      rlang::local_options(
        "rlang:::disable_trace_capture" = TRUE,
        .frame = method_env
      )
      return(TRUE)
    }
    is.character(v) &&
      length(v) > 0 &&
      (!directions || any(v %in% lay$id) || !all(v %in% names(.namedpositions)))
  }
  # The variables to move, given unnamed, fill the first of `where` and
  # `sep` that was not named: `where` if neither was named (and then a
  # direction given unnamed fills `sep`), `sep` if `where` was.
  ids_q <- NULL
  if (length(unnamed) == 1) {
    ids_q <- dots[[unnamed]]
  } else if (length(unnamed) == 0) {
    sep_v <- tryCatch(rlang::eval_tidy(sep_q), error = function(e) e)
    if (inherits(sep_v, "error") && holds_ids(sep_q, directions = FALSE)) {
      # a selection in `sep` (`where` was named, perhaps misspelled)
      ids_q <- sep_q
      sep <- 1
    } else if (holds_ids(where_q, directions = TRUE)) {
      ids_q <- where_q
      if (is.character(sep_v)) {
        where <- sep_v
        sep <- 1
      } else {
        where <- "right"
      }
    } else if (holds_ids(sep_q, directions = FALSE)) {
      ids_q <- sep_q
      sep <- 1
    }
  }
  if (is.null(ids_q)) {
    cli::cli_abort(
      c(
        "Give the names of the variables to move, unnamed after the diagram.",
        i = "For example, {.code place(dg, \"x2\", from = \"visual\", where = \"left\")}."
      ),
      call = call
    )
  }
  ids <- path_select_vars(
    x,
    ids_q,
    subject = "The variables to move must be names of",
    call = call
  )
  n <- length(ids)
  # a function of the diagram as it is now, so that a chain of steps can
  # refer to where earlier steps put things
  if (is.function(from) || rlang::is_formula(from)) {
    from <- rlang::as_function(from, call = call)(x)
  }
  # one `from` for each variable (or one for all); names are looked up
  # where the variables are before any of them moves
  froms <- if (is.character(from)) {
    if (!(length(from) %in% c(1, n)) || !all(from %in% lay$id)) {
      cli::cli_abort(
        c(
          "{.arg from} must be the name of a variable in the diagram, or one name for each variable moved, not {.val {from}}.",
          i = "Its variables are {.val {lay$id}}."
        ),
        call = call
      )
    }
    lapply(rep_len(from, n), \(f) path_whole_node(x, f))
  } else if (n == 1) {
    list(from)
  } else {
    fl <- unbind(from)
    if (!(length(fl) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg from} must be one object, or one for each of the {n} variables moved.",
          i = "It has {length(fl)}."
        ),
        call = call
      )
    }
    rep_len(fl, n)
  }
  for (arg in c("where", "sep")) {
    v <- get(arg)
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must have length 1 or one value for each of the {n} variables moved.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  carried <- path_carried(x, ids, with, call = call)
  pick <- \(v, i) if (length(v) == 1) v else v[i]
  moved <- stats::setNames(lapply(seq_len(n), \(i) {
    place(
      path_whole_node(x, ids[i]),
      from = froms[[i]],
      where = pick(where, i),
      sep = pick(sep, i)
    )
  }), ids)
  # the variables carried along move as far as the one they go with
  for (i in seq_len(n)) {
    shift <- moved[[i]]@center - path_whole_node(x, ids[i])@center
    for (v in carried[[i]]) {
      moved[[v]] <- nudge(path_whole_node(x, v), shift)
    }
  }
  path_set_nodes(x, moved)
}

#' A variable of a path diagram, or a node of an ob_graph(), by name
#' @keywords internal
#' @noRd
path_whole_node <- function(x, v) {
  if (S7::S7_inherits(x, ob_graph)) {
    return(x@nodes[v])
  }
  S7::prop(x, path_type_part(x@layout$type[match(v, x@layout$id)]))[v]
}

#' The property that holds the nodes of each type in the layout
#' @keywords internal
#' @noRd
path_type_part <- function(type) {
  unname(c(latent = "latent", observed = "observed", intercept = "intercepts")[type])
}

#' Set moved nodes, named by their variables, part by part, so that what is
#' attached to all of them is redrawn at once (path_after_move())
#' @keywords internal
#' @noRd
path_set_nodes <- function(x, moved) {
  if (S7::S7_inherits(x, ob_graph)) {
    nodes <- x@nodes
    for (v in names(moved)) {
      nodes[v] <- moved[[v]]
    }
    x@nodes <- nodes
    return(x)
  }
  if (length(x@groups) > 0) {
    # each group's own nodes move as far as those of the whole diagram
    groups <- lapply(x@groups, \(d) {
      here <- intersect(names(moved), d@layout$id)
      path_set_nodes(d, lapply(stats::setNames(here, here), \(v) {
        nudge(path_whole_node(d, v), moved[[v]]@center - path_whole_node(x, v)@center)
      }))
    })
    x@groups <- list()
    x <- path_set_nodes(x, moved)
    x@groups <- groups
    return(x)
  }
  lay <- x@layout
  ids <- names(moved)
  parts <- path_type_part(lay$type[match(ids, lay$id)])
  for (part in unique(parts)) {
    nodes <- S7::prop(x, part)
    for (i in which(parts == part)) {
      nodes[ids[i]] <- moved[[i]]
    }
    S7::prop(x, part) <- nodes
  }
  x
}

#' The indicators of a latent variable, in the order of the model
#' @keywords internal
#' @noRd
path_indicators <- function(x, v) {
  pt <- x@data
  unique(pt$rhs[pt$op == "=~" & pt$lhs == v])
}

#' Variables chosen by name, by the keywords "latent" and "observed", or by
#' a tidyselect selection among the variables of the diagram (or among its
#' latent variables only). Only variables are candidates, so node names
#' cannot clash with connector ids as they would in restyle().
#' @param quo the quosure of the choice
#' @param latent_only choose among latent variables only
#' @param subject the start of the error message for unknown names
#' @returns the names, in the order chosen
#' @keywords internal
#' @noRd
path_select_vars <- function(
    x,
    quo,
    latent_only = FALSE,
    subject = "{.arg id} must name",
    call = rlang::caller_env()) {
  lay <- x@layout
  is_graph <- S7::S7_inherits(x, ob_graph)
  latent <- if (!is_graph) lay$id[lay$type == "latent"]
  keywords <- list(latent = latent)
  if (is_graph) {
    vars <- lay$id
    what <- "nodes"
    keywords <- list(nodes = vars)
  } else if (latent_only) {
    vars <- latent
    what <- "latent variables"
  } else {
    vars <- lay$id
    what <- "variables"
    keywords$observed <- lay$id[lay$type == "observed"]
  }
  expr <- rlang::quo_get_expr(quo)
  # character vectors, written out or in a variable, can hold keywords,
  # which win over variables of the same name
  value <- NULL
  if (
    is.character(expr) ||
      (rlang::is_call(expr, "c") &&
        all(vapply(as.list(expr)[-1], is.character, logical(1))))
  ) {
    value <- rlang::eval_tidy(quo)
  } else if (
    (rlang::is_symbol(expr) && !(rlang::as_string(expr) %in% vars)) ||
      rlang::is_call(expr)
  ) {
    v <- path_eval_names(quo, if (!is_graph) x)
    if (is.character(v)) {
      value <- v
    }
  }
  chosen <- if (!is.null(value)) {
    unlist(
      lapply(value, \(v) if (v %in% names(keywords)) keywords[[v]] else v),
      use.names = FALSE
    )
  } else {
    tryCatch(
      names(tidyselect::eval_select(
        quo,
        rlang::set_names(as.list(vars), vars),
        allow_rename = FALSE
      )),
      error = function(e) {
        cli::cli_abort(
          c(
            "Could not choose {what} of the diagram.",
            i = "Its {what} are {.val {vars}}; the keywords {.val {names(keywords)}} must be given as strings, outside a selection."
          ),
          parent = e,
          call = call
        )
      }
    )
  }
  if (length(chosen) == 0) {
    cli::cli_abort(
      c(
        "No {what} were chosen.",
        i = "Its {what} are {.val {vars}}; keywords are {.val {names(keywords)}}."
      ),
      call = call
    )
  }
  bad <- setdiff(chosen, vars)
  if (anyNA(chosen) || length(bad) > 0) {
    cli::cli_abort(
      c(
        paste0(subject, " {what} in the diagram, not {.val {bad}}."),
        i = "Its {what} are {.val {vars}}; keywords are {.val {names(keywords)}}."
      ),
      call = call
    )
  }
  if (anyDuplicated(chosen)) {
    cli::cli_abort(
      "Each variable can be chosen once, but {.val {unique(chosen[duplicated(chosen)])}} {?is/are} chosen more than once.",
      call = call
    )
  }
  chosen
}

#' The variables carried along with each of the moved variables `ids`
#' (`with`): `NULL` for none, `"indicators"` for each latent variable's
#' indicators, a character vector of names (one variable moved), or a list
#' with one character vector for each variable moved. A variable is carried
#' once, and not if it is moved itself.
#' @returns a list with one character vector for each of `ids`
#' @keywords internal
#' @noRd
path_carried <- function(x, ids, with, call = rlang::caller_env()) {
  n <- length(ids)
  vars <- x@layout$id
  if (is.null(with)) {
    return(rep(list(character(0)), n))
  }
  out <- if (identical(with, "indicators")) {
    lapply(ids, \(v) path_indicators(x, v))
  } else if (is.character(with) && n == 1) {
    list(with)
  } else if (is.list(with) && length(with) == n && all(vapply(with, \(w) is.null(w) || is.character(w), logical(1)))) {
    lapply(with, \(w) w %||% character(0))
  } else {
    cli::cli_abort(
      c(
        "{.arg with} must be {.val indicators}, the names of variables to carry along, or a list with the names for each of the {n} variables moved.",
        i = "It is {.obj_type_friendly {with}}."
      ),
      call = call
    )
  }
  bad <- setdiff(unlist(out), vars)
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "{.arg with} must name variables in the diagram, not {.val {bad}}.",
        i = "Its variables are {.val {vars}}."
      ),
      call = call
    )
  }
  seen <- ids
  for (i in seq_len(n)) {
    out[[i]] <- setdiff(unique(out[[i]]), seen)
    seen <- c(seen, out[[i]])
  }
  out
}

S7::method(nudge, list(ob_path_diagram, S7::class_numeric, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, S7::class_numeric, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, 0, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, S7::class_missing, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, 0, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, ob_point, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x@x, x@y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

#' Arrange the indicators of latent variables beside them
#'
#' Puts the indicators of each latent variable chosen in `id` in a row (or
#' column) on one side of it, centered on it, in the order of the model,
#' and redraws what is attached to them once. A row above or below reads
#' left to right, and a column to the left or right reads top to bottom.
#' The indicators keep their sizes and angles: neighbors are `node_sep`
#' apart at their edges, and the row is `layer_sep` from the edge of the latent
#' variable, measured on the outlines of the nodes, so rotated nodes and
#' rows at any angle keep the same gaps. Rotate indicators (e.g., with
#' `restyle(dg, "observed", angle = 45)`) before arranging them.
#' An indicator of several latent variables is placed with the first.
#' @param x a diagram made by [ob_path_diagram()]
#' @param id which latent variables: their names, the keyword `"latent"`
#'   (the default) for all of them, or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of their names
#'   (e.g., `starts_with("eta")`). Names given in order (e.g., `c(eta,
#'   xi)`) keep it, which matters when `where` or `layer_sep` has one value for
#'   each; helpers such as `starts_with()` and the keyword follow the order
#'   of the diagram.
#' @param where the side the indicators go on: numeric (degrees), an angle,
#'   or a named direction (e.g., `"below"`, `"right"`); one for all, or one
#'   for each latent variable
#' @param layer_sep distance between the edge of the latent variable and the
#'   nearest edges of its indicators; one for all, or one for each
#' @param node_sep distance between the edges of neighboring indicators
#' @returns the diagram, with the indicators moved
#' @seealso [place_path_diagram] to move variables, and to carry their
#'   indicators along (`with = "indicators"`)
#' @export
#' @examples
#' m <- "
#' xi =~ x1 + x2
#' eta =~ y1 + y2
#' eta ~ xi
#' "
#' dg <- ob_path_diagram(m, direction = "right")
#' arrange_indicators(dg, c("xi", "eta"), where = c("left", "right"))
#'
#' \donttest{
#' # move eta to the right of xi, then put the indicators below and above
#' dg |>
#'   place("eta", from = "xi", where = "right", sep = 4) |>
#'   arrange_indicators(c("xi", "eta"), where = c("below", "above"))
#' }
arrange_indicators <- function(x, id = "latent", where = "below", layer_sep = 2, node_sep = 0.25) {
  call <- rlang::current_env()
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  lay <- x@layout
  id <- path_select_vars(x, rlang::enquo(id), latent_only = TRUE, call = call)
  n <- length(id)
  for (arg in c("where", "layer_sep")) {
    v <- get(arg)
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must have length 1 or one value for each of the {n} latent variables.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  if (!is.numeric(layer_sep) || anyNA(layer_sep) || !is.numeric(node_sep) || length(node_sep) != 1 || is.na(node_sep)) {
    cli::cli_abort(
      "{.arg layer_sep} and {.arg node_sep} must be numbers.",
      call = call
    )
  }
  where <- if (S7::S7_inherits(where, ob_angle)) {
    rep_len(where@degree, n)
  } else {
    rep_len(vapply(as.list(where), \(w) degree(w)@degree, numeric(1)), n)
  }
  layer_sep <- rep_len(layer_sep, n)
  node_of <- \(v) {
    S7::prop(x, if (lay$type[lay$id == v] == "latent") "latent" else "observed")[v]
  }
  placed <- character(0)
  moved <- list()
  for (i in seq_len(n)) {
    ind <- setdiff(path_indicators(x, id[i]), c(placed, id))
    if (length(ind) == 0) {
      next
    }
    placed <- c(placed, ind)
    th <- where[i] * pi / 180
    out <- c(cos(th), sin(th))
    # along the row: of the two directions at right angles, the one that
    # points more to the right, or else down
    cands <- list(c(cos(th - pi / 2), sin(th - pi / 2)), c(cos(th + pi / 2), sin(th + pi / 2)))
    k <- if (abs(cands[[1]][1] - cands[[2]][1]) > 1e-9) {
      which.max(c(cands[[1]][1], cands[[2]][1]))
    } else {
      which.min(c(cands[[1]][2], cands[[2]][2]))
    }
    along <- cands[[k]]
    nodes <- lapply(ind, node_of)
    # the width of each node along a direction, from its outline, so that
    # rotated nodes and rows at any angle are spaced by their true edges
    extent <- \(o, d) {
      pg <- tryCatch(o@polygon, error = \(e) NULL)
      if (is.null(pg) || nrow(pg) == 0) {
        bb <- o@bounding_box
        return(abs(bb@width * d[1]) + abs(bb@height * d[2]))
      }
      diff(range(pg$x * d[1] + pg$y * d[2]))
    }
    wide <- vapply(nodes, extent, numeric(1), d = along)
    deep <- vapply(nodes, extent, numeric(1), d = out)
    lv <- node_of(id[i])
    center <- c(lv@center@x, lv@center@y)
    edge <- lv@point_at(degree(where[i]))
    reach <- sqrt(sum((c(edge@x, edge@y) - center)^2))
    offsets <- cumsum(c(0, (wide[-1] + wide[-length(wide)]) / 2 + node_sep))
    offsets <- offsets - mean(range(offsets))
    for (j in seq_along(ind)) {
      p <- center + out * (reach + layer_sep[i] + deep[j] / 2) + along * offsets[j]
      moved[[ind[j]]] <- nudge(nodes[[j]], p[1] - nodes[[j]]@center@x, p[2] - nodes[[j]]@center@y)
    }
  }
  if (length(moved) == 0) {
    return(x)
  }
  path_set_nodes(x, moved)
}

#' Move variables of a diagram by a distance
#' @keywords internal
#' @noRd
path_nudge <- function(x, dx, dy, id, with, call) {
  id <- if (rlang::quo_is_null(id)) {
    x@layout$id
  } else {
    path_select_vars(x, id, call = call)
  }
  n <- length(id)
  if (!(length(dx) %in% c(1, n)) || !(length(dy) %in% c(1, n))) {
    cli::cli_abort(
      "{.arg x} and {.arg y} must have length 1 or one value for each of the {n} variables moved.",
      call = call
    )
  }
  dx <- rep_len(dx, n)
  dy <- rep_len(dy, n)
  carried <- path_carried(x, id, with, call = call)
  moved <- list()
  for (i in seq_len(n)) {
    for (v in c(id[i], carried[[i]])) {
      moved[[v]] <- nudge(path_whole_node(x, v), dx[i], dy[i])
    }
  }
  path_set_nodes(x, moved)
}

#' After nodes have moved: record their positions, turn their variances
#' (or error nodes) away from the variables they are connected to, move
#' their error nodes and labels, and redraw their connectors. Nodes moved
#' together are all recorded first, so that each is redrawn once, from
#' where all of them are.
#' @param ids the ids of the nodes that moved
#' @keywords internal
#' @noRd
path_after_move <- function(x, ids) {
  x <- path_free_riders(x, ids)
  lay <- x@layout
  bends_before <- path_bends(x)
  node_of <- \(id) {
    S7::prop(x, path_type_part(lay$type[lay$id == id]))[id]
  }
  moved <- stats::setNames(lapply(ids, node_of), ids)
  k <- match(ids, lay$id)
  x@layout$x[k] <- vapply(moved, \(o) o@center@x, numeric(1))
  x@layout$y[k] <- vapply(moved, \(o) o@center@y, numeric(1))
  # moved nodes are no longer in a layer
  x@layout$rank[k] <- NA_integer_
  x@layout$order[k] <- NA_integer_

  errors_moved <- FALSE
  for (id in ids) {
    # its variance (or error node) points away from the variables it is
    # connected to by paths, to the nearest side
    linked <- unique(unlist(lapply(x@recipes, \(r) {
      if (r$role %in% c("loading", "regression") && id %in% r$vars) {
        setdiff(r$vars, id)
      }
    })))
    # (the variance of a random effect stays on its side)
    on_error <- isTRUE(x@recipes[[paste(id, "~~", id)]]$on_error)
    if (length(linked) > 0 && !on_error) {
      others <- x@layout[x@layout$id %in% linked, ]
      angle <- atan2(
        moved[[id]]@center@y - mean(others$y),
        moved[[id]]@center@x - mean(others$x)
      ) * 180 / pi
      x@outward[[id]] <- (round(angle / 90) * 90) %% 360
    }

    # move its error node, if it has one
    eid <- paste0("e_", id)
    if (!is.null(x@errors) && eid %in% x@errors@id) {
      x@errors[eid] <- path_place_error(x, id, from = moved[[id]])
      errors_moved <- TRUE
    }
  }
  if (errors_moved) {
    x@error_labels <- path_error_labels(x)
  }

  touched <- names(x@recipes)[vapply(
    x@recipes,
    \(r) any(ids %in% r$vars) || r$role == "moderation",
    logical(1)
  )]
  # paths elsewhere that bent around the node where it was, or now would
  # cross it where it is
  bends_after <- path_bends(x)
  rebent <- names(bends_after)[!vapply(
    names(bends_after),
    \(n) identical(bends_before[[n]], bends_after[[n]]),
    logical(1)
  )]
  x <- path_rebuild(x, union(touched, rebent))
  if (isTRUE(path_riding$on)) {
    return(x)
  }
  path_spread_moderator_labels(multilevel_spread_labels(x))
}

#' The computed `arc_bend` of each loading and regression (`NULL` for a
#' straight path), from the layout: what path_geometry() would give
#' @keywords internal
#' @noRd
path_bends <- function(x) {
  keep <- vapply(
    x@recipes,
    \(r) r$role %in% c("loading", "regression") && !isTRUE(r$straight),
    logical(1)
  )
  reach <- path_reaches(x)
  lapply(x@recipes[keep], \(r) path_bend(x, r, reach = reach))
}

#' How far each variable of the layout reaches from its center: the larger
#' of its extents to the right (0 degrees) and up (90 degrees). Measured for
#' all the variables at once, because making each node again (path_node())
#' for each path that might cross it is slow.
#' @param extra ids of nodes that are not in the layout yet
#' @keywords internal
#' @noRd
path_reaches <- function(x, extra = character(0)) {
  ids <- c(x@layout$id, extra)
  out <- stats::setNames(rep(NA_real_, length(ids)), ids)
  for (part in c("latent", "observed")) {
    nodes <- S7::prop(x, part)
    if (is.null(nodes) || length(nodes@id) == 0) {
      next
    }
    r0 <- (nodes@point_at(degree(0)) - nodes@center)@r
    r90 <- (nodes@point_at(degree(90)) - nodes@center)@r
    out[nodes@id] <- pmax(r0, r90)
  }
  out
}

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
#' model cross on their way to the same indicators, each node's labels get a
#' coordinate of their own, a label apart and centered on the shared one.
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
#'   paths from error nodes), `"loadings"`, `"regressions"`, and `"error
#'   paths"`; or a <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of
#'   the `id`s, such as `starts_with("visual =~")`. Only paths can be
#'   chosen.
#' @param position where along the paths the labels go, from 0 (the start
#'   of each path) to 1 (its end). The labels of paths between the same two
#'   layers line up where this position falls on them, on average. `NULL`
#'   (with no `value`) removes the alignment of the chosen paths, putting
#'   their labels back at the middle of each path (e.g., before placing a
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
  path_realign(x, warn_last = TRUE, call = call)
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
  objects <- path_objects(x@paths)
  if (length(objects) == 0) {
    return(x)
  }
  ids <- vapply(objects, \(o) o@id, character(1))
  axis <- if (x@direction %in% c("up", "down")) "y" else "x"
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
    if (is.null(target)) {
      target <- mean(vapply(
        objects[kg],
        \(o) S7::prop(o@midpoint(a$position), axis),
        numeric(1)
      ))
    }
    targets <- path_stack_targets(x, objects[kg], ids[kg], axis, target)
    for (j in seq_along(kg)) {
      i <- kg[j]
      o <- objects[[i]]
      p <- path_point_at(o, axis, targets[j])
      if (is.null(p)) {
        if (warn) {
          missed <- c(missed, ids[i])
          next
        }
        p <- o@midpoint(a$position)
      }
      if (!S7::S7_inherits(o, ob_segment)) {
        o@label_sloped <- FALSE
      }
      if (S7::S7_inherits(o, ob_bezier)) {
        o@label@position <- NA_real_
      }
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
  x@paths <- path_bind(objects)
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
  em <- max(path_label_em, path_layout_side(x@layout) * path_label_share)
  size <- path_text_size(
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

S7::method(str, ob_path_diagram) <- function(object, ...) {
  cat("<ob_path_diagram>\n")
  for (nm in path_diagram_part_names) {
    o <- S7::prop(object, nm)
    what <- if (is.null(o)) {
      "NULL"
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      paste0("<ob_shape_list> of ", length(o))
    } else {
      paste0("<", S7::S7_class(o)@name, "> of ", o@length)
    }
    cat(" @ ", format(nm, width = 12), ": ", what, "\n", sep = "")
  }
  cat(" @ layout      : ", nrow(object@layout), " variables\n", sep = "")
  cat(" @ data        : ", nrow(object@data), " parameters\n", sep = "")
  if (length(object@groups) > 0) {
    cat(" @ groups      : ", paste(names(object@groups), collapse = ", "), "\n", sep = "")
  }
  invisible(object)
}
