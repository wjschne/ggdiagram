# Path diagrams from lavaan models ----
#
# Design: dev/lavaan-design.md. `path_layout()` places the variables of a
# model; `path_diagram()` (to come) builds the objects from it.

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
