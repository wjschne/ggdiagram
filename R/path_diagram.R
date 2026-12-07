# Path diagrams from lavaan models ----
#
# Design: dev/lavaan-design.md. `path_layout()` places the variables of a
# model; `path_diagram()` builds the objects from it.

# Layout ----

#' Positions of the variables of a lavaan model in a path diagram
#'
#' Variables are placed in layers (ranks). Indicators of latent variables and
#' variables with no predictors form the first layer; a latent variable is
#' one layer beyond its indicators, and an outcome one layer beyond its
#' latest predictor (the longest path). Within the first layer, variables
#' follow the order of the model syntax, with each latent variable's
#' indicators kept together. Each later variable is centered over its
#' anchors: a latent variable over its primary indicators (those that load
#' most on it), other variables over their predictors. Variables that would
#' overlap are spread apart.
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param direction direction from the first layer to the last: `"up"`,
#'   `"right"`, `"down"`, or `"left"`. The default is `"up"` for models with
#'   latent variables and `"right"` for models without them.
#' @param spacing distance between the centers of neighboring variables in a
#'   layer
#' @param rank_spacing distance between layers
#' @returns a tibble with one row per variable: `id` (name), `type`
#'   (`"observed"` or `"latent"`), `rank` (layer, from 1), `order` (place in
#'   its layer, from 1), and `x` and `y` (center)
#' @keywords internal
#' @noRd
path_layout <- function(
  model,
  direction = NULL,
  spacing = 2.75,
  rank_spacing = 3.5
) {
  call <- rlang::current_env()
  pt <- path_partable(model, call = call)

  latents <- unique(pt$lhs[pt$op == "=~"])
  vars <- path_variables(pt)
  type <- ifelse(vars %in% latents, "latent", "observed")

  if (is.null(direction)) {
    direction <- if (length(latents) > 0) "up" else "right"
  }
  direction <- rlang::arg_match(
    direction,
    c("up", "right", "down", "left"),
    error_call = call
  )

  # edges point from the first layer outward: indicator -> latent, and
  # predictor -> outcome
  edges <- rbind(
    data.frame(
      from = pt$rhs[pt$op == "=~"],
      to = pt$lhs[pt$op == "=~"]
    ),
    data.frame(
      from = pt$rhs[pt$op == "~"],
      to = pt$lhs[pt$op == "~"]
    )
  )
  rnk <- path_ranks(vars, edges, call = call)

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
  # keep each latent variable's indicators together, in syntax order
  key <- ifelse(
    is.na(primary[first]),
    match(first, vars),
    match(primary[first], vars)
  )
  first <- first[order(key, match(first, vars))]
  u[first] <- (seq_along(first) - 1) * spacing
  for (r in sort(unique(rnk[rnk > 1]))) {
    layer <- vars[rnk == r]
    wanted <- vapply(layer, \(v) {
      a <- anchors[[v]]
      a <- a[!is.na(u[a])]
      if (length(a) == 0) NA_real_ else mean(u[a])
    }, numeric(1))
    # variables with no placed anchors go after the others
    no_anchor <- is.na(wanted)
    if (any(no_anchor)) {
      start <- if (all(no_anchor)) 0 else max(wanted, na.rm = TRUE) + spacing
      wanted[no_anchor] <- start + (seq_len(sum(no_anchor)) - 1) * spacing
    }
    u[layer] <- path_spread(wanted, spacing)
  }

  # order within each layer, and center the whole diagram on 0
  ord <- stats::ave(u, rnk, FUN = \(z) rank(z, ties.method = "first"))
  u <- u - mean(range(u))
  v <- (rnk - 1) * rank_spacing
  xy <- switch(
    direction,
    up = list(x = u, y = v),
    down = list(x = u, y = -v),
    right = list(x = v, y = -u),
    left = list(x = -v, y = -u)
  )

  tibble::tibble(
    id = vars,
    type = type,
    rank = as.integer(rnk),
    order = as.integer(ord),
    x = unname(xy$x),
    y = unname(xy$y)
  ) |>
    dplyr::arrange(.data$rank, .data$order)
}

#' The parameter table a path diagram is drawn from
#'
#' Keeps loadings, regressions, and (co)variances, and stops for what the
#' first version cannot draw: several groups or levels, and composites.
#' @keywords internal
#' @noRd
path_partable <- function(model, call = rlang::caller_env()) {
  pt <- as_partable(model, arg = "model", call = call)
  pt <- as.data.frame(pt)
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
  pt <- pt[pt$op %in% c("=~", "~", "~~"), , drop = FALSE]
  if (nrow(pt) == 0) {
    cli::cli_abort(
      "{.arg model} has no loadings ({.code =~}), regressions ({.code ~}), or covariances ({.code ~~}) to draw.",
      call = call
    )
  }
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
#' otherwise one more than the highest layer among them (the longest path)
#' @keywords internal
#' @noRd
path_ranks <- function(vars, edges, call = rlang::caller_env()) {
  rank <- stats::setNames(rep(NA_integer_, length(vars)), vars)
  visiting <- character(0)
  visit <- function(v) {
    if (!is.na(rank[[v]])) {
      return(rank[[v]])
    }
    if (v %in% visiting) {
      loop <- c(visiting[seq(match(v, visiting), length(visiting))], v)
      cli::cli_abort(
        c(
          "Path diagrams of nonrecursive models (with feedback loops) are not supported yet.",
          x = "The loop is {.val {paste(rev(loop), collapse = ' -> ')}}."
        ),
        call = call
      )
    }
    visiting <<- c(visiting, v)
    from <- unique(edges$from[edges$to == v])
    r <- if (length(from) == 0) 1L else 1L + max(vapply(from, visit, integer(1)))
    visiting <<- setdiff(visiting, v)
    rank[[v]] <<- r
    r
  }
  for (v in vars) visit(v)
  rank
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
  size <- if ("std.all" %in% names(ld)) {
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
#' order and their mean
#' @keywords internal
#' @noRd
path_spread <- function(wanted, spacing) {
  o <- order(wanted)
  w <- wanted[o]
  placed <- w
  for (i in seq_along(placed)[-1]) {
    placed[i] <- max(placed[i], placed[i - 1] + spacing)
  }
  placed <- placed - mean(placed) + mean(w)
  out <- wanted
  out[o] <- placed
  out
}

# path_diagram ----

#' Path diagrams from lavaan models
#'
#' Makes a path diagram of a lavaan model as ordinary ggdiagram objects:
#' nodes for the observed and latent variables, paths for loadings and
#' regressions, and variances and covariances, labeled with the estimates.
#' Add it to a plot with `ggdiagram() + path_diagram(fit)`. Because each
#' part is an ordinary object, anything can be changed before plotting
#' (e.g., `dg$latent["F"] <- nudge(dg$latent["F"], x = 1)`).
#'
#' The variables are placed in layers. Indicators of latent variables and
#' variables with no predictors form the first layer; a latent variable is
#' one layer beyond its indicators, and an outcome one layer beyond its
#' latest predictor. Within the first layer, variables follow the order of
#' the model syntax, with each latent variable's indicators kept together,
#' so writing the model in reading order gives a tidy diagram. Each latent
#' variable is centered over the indicators that load on it most, and each
#' outcome over its predictors.
#'
#' Models with several groups or levels, composites (`<~`), or feedback
#' loops are not supported yet. Thresholds (`|`), defined parameters
#' (`:=`), and intercepts are not drawn.
#' @param model a lavaan fit object, lavaan model syntax, or a lavaan
#'   parameter table. Estimates are shown only when it has them (a fit, or
#'   a table with estimate columns).
#' @param direction direction from the first layer to the last: `"up"`,
#'   `"right"`, `"down"`, or `"left"`. The default is `"up"` for models with
#'   latent variables and `"right"` for models without them.
#' @param estimates which estimates label the paths, variances, and
#'   covariances: `"std.all"` (standardized), `"est"` (unstandardized),
#'   `"std.lv"` (latent variables standardized), or `"none"`. The default is
#'   `"std.all"` when `model` has estimates and `"none"` when it does not.
#' @param residuals how residual variances are drawn: `"variance"` (a
#'   double-headed arrow on the variable), `"error"` (an error node with a
#'   path to each variable that has predictors or is an indicator, labeled
#'   with the residual variance just beyond it), or `"none"`. Variables with
#'   no predictors get variance arrows unless `residuals = "none"`.
#' @param signif if `TRUE`, stars mark estimates by their p-values (`*`
#'   below .05, `**` below .01, `***` below .001).
#' @param labels a named character vector of node labels (e.g.,
#'   `c(x1 = "Visual<br>Perception")`); variables not named keep their
#'   names. Labels can use markdown, as in [ob_label()].
#' @param observed,latent,error functions that make the nodes, called with
#'   `center`, `label`, and `id`. Use [redefault()] to style them (e.g.,
#'   `latent = redefault(ob_latent, fill = "gray90")`).
#' @param path function that makes loadings and regressions, called with
#'   `from`, `to`, and `label`, such as [connect()] or a [redefault()] of it
#' @param variance,covariance functions that make variances and
#'   covariances, such as [ob_variance()] and [ob_covariance()] or
#'   [redefault()]s of them
#' @param spacing distance between the centers of neighboring variables in a
#'   layer
#' @param rank_spacing distance between layers
#' @returns A list of class `ggdiagram_path_diagram` with the parts of the
#'   diagram, each `NULL` if the model has none:
#'   * `observed`: an [`ob_ellipse`] of the observed variables, with their
#'     names as `id`
#'   * `latent`: an [`ob_circle`] of the latent variables, with their names
#'     as `id`
#'   * `errors`: an [`ob_circle`] of error nodes (with `residuals = "error"`),
#'     with `id`s such as `"e_x1"`
#'   * `error_labels`: an [`ob_label`] of the residual variances, beside the
#'     error nodes
#'   * `paths`: loadings, regressions, and paths from error nodes
#'   * `variances`: variances and residual variances
#'   * `covariances`: covariances
#'   * `layout`: the positions of the variables (a tibble with `id`, `type`,
#'     `rank`, `order`, `x`, and `y`)
#'   * `data`: the parameter table the diagram was made from
#' @seealso [ob_observed()], [ob_latent()], and [ob_error()] for the nodes,
#'   and [get_depth()]
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' "
#' fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#' dg <- path_diagram(fit)
#' dg
#' ggdiagram(font_size = 14) + dg
#'
#' # parts can be changed before plotting
#' dg$latent@fill <- "gray90"
#' ggdiagram(font_size = 14) + dg
path_diagram <- function(
  model,
  direction = NULL,
  estimates = NULL,
  residuals = c("variance", "error", "none"),
  signif = FALSE,
  labels = NULL,
  observed = ob_observed,
  latent = ob_latent,
  error = ob_error,
  path = connect,
  variance = ob_variance,
  covariance = ob_covariance,
  spacing = 2.75,
  rank_spacing = 3.5
) {
  call <- rlang::current_env()
  residuals <- rlang::arg_match(residuals, error_call = call)
  pt <- path_partable(model, call = call)
  lay <- path_layout(
    pt,
    direction = direction,
    spacing = spacing,
    rank_spacing = rank_spacing
  )
  direction <- path_direction(lay)
  est <- path_estimate_labels(pt, estimates, signif, call = call)

  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)))) {
    cli::cli_abort(
      "{.arg labels} must be a named character vector, not {.obj_type_friendly {labels}}.",
      call = call
    )
  }
  node_label <- function(ids) {
    out <- ids
    hit <- ids %in% names(labels)
    out[hit] <- labels[ids[hit]]
    unname(out)
  }

  make_nodes <- function(fn, type) {
    d <- lay[lay$type == type, ]
    if (nrow(d) == 0) {
      return(NULL)
    }
    fn(
      center = ob_point(d$x, d$y),
      label = node_label(d$id),
      id = d$id
    )
  }
  obs_nodes <- make_nodes(observed, "observed")
  lat_nodes <- make_nodes(latent, "latent")
  node <- function(v) {
    if (lay$type[match(v, lay$id)] == "latent") lat_nodes[v] else obs_nodes[v]
  }

  # loadings (latent -> indicator) and regressions (predictor -> outcome)
  is_edge <- pt$op %in% c("=~", "~")
  edges <- pt[is_edge, , drop = FALSE]
  edge_from <- ifelse(edges$op == "=~", edges$lhs, edges$rhs)
  edge_to <- ifelse(edges$op == "=~", edges$rhs, edges$lhs)
  paths <- purrr::pmap(
    list(edge_from, edge_to, est[is_edge]),
    \(f, t, lb) path(from = node(f), to = node(t), label = path_label(lb))
  )

  # residual variances: on the variable, or on an error node
  is_self <- pt$op == "~~" & pt$lhs == pt$rhs
  self <- pt[is_self, , drop = FALSE]
  outward <- path_outward(lay, direction)
  variances <- list()
  err_nodes <- NULL
  error_labels <- NULL
  if (residuals != "none" && nrow(self) > 0) {
    has_error <- residuals == "error" & self$lhs %in% edge_to
    if (any(has_error)) {
      err_ids <- self$lhs[has_error]
      err_est <- est[is_self][has_error]
      err_nodes <- path_bind(purrr::map(err_ids, \(v) {
        place(
          error(id = paste0("e_", v)),
          from = node(v),
          where = outward[[v]],
          sep = 0.75
        )
      }))
      # an error node's residual variance labels it from just beyond it: a
      # variance loop on a node this small is too short for ggarrow to draw
      lb_keep <- nzchar(err_est)
      if (any(lb_keep)) {
        error_labels <- path_bind(purrr::map2(
          err_ids[lb_keep],
          err_est[lb_keep],
          \(v, lb) {
            ob_label(
              lb,
              center = err_nodes[paste0("e_", v)]@point_at(degree(outward[[v]])),
              polar_just = ob_polar(degree(outward[[v]]), r = 1.2)
            )
          }
        ))
      }
      paths <- c(
        paths,
        purrr::map(err_ids, \(v) {
          path(from = err_nodes[paste0("e_", v)], to = node(v))
        })
      )
    }
    keep <- !has_error
    variances <- purrr::pmap(
      list(self$lhs[keep], est[is_self][keep]),
      \(v, lb) {
        variance(
          node(v),
          where = outward[[v]],
          label = path_label(lb, outward = outward[[v]])
        )
      }
    )
  }

  # covariances, bent away from the middle of the diagram
  is_pair <- pt$op == "~~" & pt$lhs != pt$rhs
  pairs <- pt[is_pair, , drop = FALSE]
  middle <- c(mean(lay$x), mean(lay$y))
  covariances <- purrr::pmap(
    list(pairs$lhs, pairs$rhs, est[is_pair]),
    \(a, b, lb) {
      pa <- unlist(lay[lay$id == a, c("x", "y")])
      pb <- unlist(lay[lay$id == b, c("x", "y")])
      v <- pb - pa
      w <- middle - (pa + pb) / 2
      # the curve bulges to the left of a -> b; swap if the middle is there
      if (-v[[2]] * w[[1]] + v[[1]] * w[[2]] > 0) {
        tmp <- a
        a <- b
        b <- tmp
      }
      covariance(node(a), node(b), label = path_label(lb))
    }
  )

  structure(
    list(
      observed = obs_nodes,
      latent = lat_nodes,
      errors = err_nodes,
      error_labels = error_labels,
      paths = path_bind(paths),
      variances = path_bind(variances),
      covariances = path_bind(covariances),
      layout = lay,
      data = pt
    ),
    class = "ggdiagram_path_diagram"
  )
}

#' Direction of a layout, read back from its coordinates
#' @keywords internal
#' @noRd
path_direction <- function(lay) {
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
#' layer, forward for the last, and to the side in between
#' @keywords internal
#' @noRd
path_outward <- function(lay, direction) {
  angles <- switch(
    direction,
    up = c(back = 270, forward = 90, side = 0),
    down = c(back = 90, forward = 270, side = 0),
    right = c(back = 180, forward = 0, side = 270),
    left = c(back = 0, forward = 180, side = 270)
  )
  last <- max(lay$rank)
  a <- ifelse(
    lay$rank == 1,
    angles[["back"]],
    ifelse(lay$rank == last, angles[["forward"]], angles[["side"]])
  )
  stats::setNames(as.list(a), lay$id)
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
  if (is.null(estimates)) {
    estimates <- if ("std.all" %in% names(pt)) "std.all" else "none"
  }
  estimates <- rlang::arg_match(estimates, choices, error_call = call)
  if (estimates == "none") {
    return(rep("", nrow(pt)))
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
    scales::number(x, accuracy = 0.01)
  } else {
    round_probability(x, accuracy = 0.01, round_zero_one = FALSE)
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
  if (length(x) == 1) {
    return(x[[1]])
  }
  classes <- vapply(x, \(o) S7::S7_class(o)@name, character(1))
  if (length(unique(classes)) == 1) {
    bind(x)
  } else {
    ob_shape_list(x)
  }
}

# methods ----

#' @keywords internal
#' @noRd
path_diagram_parts <- function(x) {
  parts <- x[c(
    "covariances",
    "variances",
    "paths",
    "errors",
    "observed",
    "latent",
    "error_labels"
  )]
  Filter(Negate(is.null), parts)
}

S7::method(
  update_ggplot,
  list(S7::new_S3_class("ggdiagram_path_diagram"), class_ggplot)
) <- function(object, plot, ...) {
  for (part in path_diagram_parts(object)) {
    plot <- plot + as.geom(part)
  }
  plot
}

#' @export
print.ggdiagram_path_diagram <- function(x, ...) {
  count <- function(o) {
    if (is.null(o)) {
      0L
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      length(o)
    } else {
      o@length
    }
  }
  cat("<ggdiagram_path_diagram>\n")
  parts <- c(
    observed = count(x$observed),
    latent = count(x$latent),
    errors = count(x$errors),
    "error labels" = count(x$error_labels),
    paths = count(x$paths),
    variances = count(x$variances),
    covariances = count(x$covariances)
  )
  cat(paste0("* ", names(parts), ": ", parts, "\n"), sep = "")
  cat("Add it to a plot with `ggdiagram() + x`.\n")
  invisible(x)
}
