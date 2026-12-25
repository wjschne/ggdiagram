# Path diagrams of multilevel models (Curran & Bauer, 2007), from lme4 fits.
#
# They are `ob_path_diagram` objects. A coefficient that varies among groups
# (or depends on a level-2 variable) is a latent node that rides on its
# level-1 path, and its random effect is that node's error node. The recipes
# of the diagram have three entries of their own: `straight` (a path that
# does not bend around nodes), `rider` and `rides` (the node on a path, and
# how far along it is), and `on_error` (a variance or covariance drawn on
# error nodes).

# Reading the model ----

#' The parts of a multilevel model
#'
#' Every column of the fixed effects is a level-1 term times a level-2 term,
#' either of which can be 1. The column `x:w` is the effect of `w` on the
#' slope of `x`, and `w` is its effect on the intercept (the slope of 1).
#' @returns a list with the name of the outcome, the terms at each level
#'   (`"1"` first), a table of fixed effects (`l1`, `l2`, `est`), the
#'   covariances of the random effects, and the residual variance
#' @keywords internal
#' @noRd
multilevel_parts <- function(fit, call = rlang::caller_env()) {
  rlang::check_installed("lme4", "to draw multilevel models.", call = call)
  if (!inherits(fit, "lmerMod")) {
    cli::cli_abort(
      c(
        "Only linear multilevel models, fitted with {.fn lme4::lmer}, can be drawn.",
        i = "{.arg model} is {.obj_type_friendly {fit}}."
      ),
      call = call
    )
  }
  groups <- lme4::getME(fit, "flist")
  covs <- lme4::VarCorr(fit)
  if (length(groups) != 1 || length(covs) != 1) {
    cli::cli_abort(
      c(
        "Only models with one grouping variable and one set of random effects can be drawn.",
        i = "This one has {length(groups)} grouping variable{?s} ({.val {names(groups)}}) and {length(covs)} set{?s} of random effects."
      ),
      call = call
    )
  }
  columns <- lme4::getME(fit, "X")
  random_columns <- as.matrix(lme4::getME(fit, "mmList")[[1]])
  est <- lme4::fixef(fit)
  split_name <- \(x) lapply(strsplit(x, ":", fixed = TRUE), setdiff, "(Intercept)")
  terms <- split_name(names(est))
  random <- split_name(rownames(covs[[1]]))
  # a level-2 variable has one value in each group; one that is only in an
  # interaction is looked up in the data
  data <- stats::model.frame(fit)
  values <- function(v) {
    if (v %in% colnames(columns)) {
      columns[, v]
    } else if (v %in% colnames(random_columns)) {
      random_columns[, v]
    } else if (is.numeric(data[[v]])) {
      c(data[[v]])
    }
  }
  singles <- unique(unlist(c(terms, random)))
  level_2 <- vapply(singles, \(v) {
    x <- values(v)
    if (is.null(x)) {
      cli::cli_abort(
        c(
          "The level of {.val {v}} is not known, because it is only in an interaction.",
          i = "Add its main effect to the model."
        ),
        call = call
      )
    }
    spread <- tapply(x, groups[[1]], \(z) diff(range(z)))
    all(spread <= 1e-8 * max(1, abs(x)))
  }, logical(1))
  part <- function(term, second) {
    kept <- term[level_2[term] == second]
    if (length(kept) == 0) "1" else paste(kept, collapse = ":")
  }
  fixed <- tibble::tibble(
    l1 = vapply(terms, part, "", second = FALSE),
    l2 = vapply(terms, part, "", second = TRUE),
    est = unname(est)
  )
  varies <- vapply(random, part, "", second = TRUE) != "1"
  if (any(varies)) {
    cli::cli_abort(
      "The effect of {.val {rownames(covs[[1]])[varies]}} cannot vary among the groups of {.val {names(groups)}}, because it has one value in each.",
      call = call
    )
  }
  random <- vapply(random, part, "", second = FALSE)
  first <- \(x) unique(c(if ("1" %in% x) "1", x))
  list(
    outcome = rlang::as_label(stats::formula(fit)[[2]]),
    l1 = first(c(fixed$l1, random)),
    l2 = first(fixed$l2),
    fixed = fixed,
    tau = matrix(c(covs[[1]]), length(random), dimnames = list(random, random)),
    sigma2 = stats::sigma(fit)^2
  )
}

# The diagram ----

#' Everything `ob_path_diagram()` needs for a multilevel model: its nodes,
#' where they go, and the recipes of its connectors
#' @keywords internal
#' @noRd
multilevel_diagram <- function(
  model,
  estimates,
  residuals,
  labels,
  path_text,
  observed,
  latent,
  error,
  intercept,
  row_sep,
  column_sep,
  error_sep,
  call = rlang::caller_env()
) {
  m <- multilevel_parts(model, call = call)
  estimates <- false_to_none(estimates %||% "est", "estimates", c("est", "symbols", "none"), call = call)
  if (!rlang::is_string(estimates) || !(estimates %in% c("est", "symbols", "none"))) {
    cli::cli_abort(
      c(
        "{.arg estimates} must be {.val est}, {.val symbols}, or {.val none} for a multilevel model, not {.val {estimates}}.",
        i = "{.pkg lme4} gives no standardized estimates."
      ),
      call = call
    )
  }

  # Terms are numbered from 0 for the intercept.
  number <- \(terms) stats::setNames(seq_along(terms) - ("1" %in% terms), terms)
  p <- number(m$l1)
  q <- number(m$l2)
  coef_id <- \(term) ifelse(term == "1", "b_intercept", paste0("b_", term))
  from_l1 <- ifelse(m$l1 == "1", "1_1", m$l1)
  from_l2 <- ifelse(m$l2 == "1", "1_2", m$l2)
  y <- m$outcome

  # A coefficient has a node if it varies among groups or depends on a
  # level-2 variable. Otherwise its path has its label.
  random <- m$l1 %in% rownames(m$tau)
  has_node <- random | m$l1 %in% m$fixed$l1[m$fixed$l2 != "1"]
  used_l2 <- m$l2 %in% m$fixed$l2[m$fixed$l1 %in% m$l1[has_node]]

  # The parameters, as in lavaan's table
  effects <- m$fixed
  effects$on_path <- !effects$l1 %in% m$l1[has_node]
  row <- \(lhs, op, rhs, est, symbol) {
    tibble::tibble(lhs = lhs, op = op, rhs = rhs, est = est, symbol = symbol)
  }
  pairs <- which(upper.tri(m$tau), arr.ind = TRUE)
  taus <- rownames(m$tau)
  # in the order of the terms
  pairs <- t(apply(pairs, 1, \(k) k[order(p[taus[k]])], simplify = TRUE))
  dim(pairs) <- c(length(pairs) / 2, 2)
  pt <- rbind(
    row(y, "~", from_l1, NA_real_, ""),
    row(
      ifelse(effects$on_path, y, coef_id(effects$l1)),
      "~",
      ifelse(effects$on_path, from_l1[match(effects$l1, m$l1)], from_l2[match(effects$l2, m$l2)]),
      effects$est,
      paste0("*&gamma;*~", p[effects$l1], q[effects$l2], "~")
    ),
    row(coef_id(taus), "~~", coef_id(taus), diag(m$tau), paste0("*&tau;*~", p[taus], p[taus], "~")),
    if (nrow(pairs) > 0) {
      a <- taus[pairs[, 1]]
      b <- taus[pairs[, 2]]
      row(coef_id(a), "~~", coef_id(b), m$tau[cbind(a, b)], paste0("*&tau;*~", p[a], p[b], "~"))
    },
    row(y, "~~", y, m$sigma2, "*&sigma;*^2^")
  )
  # a path with a label of its own replaces the one without
  key <- paste(pt$lhs, pt$op, pt$rhs)
  pt <- pt[!(is.na(pt$est) & key %in% key[!is.na(pt$est)]), ]
  pt$free <- 1
  text <- switch(
    estimates,
    symbols = pt$symbol,
    none = rep("", nrow(pt)),
    ifelse(is.na(pt$est), "", path_estimate_labels(as.data.frame(pt), "est", FALSE, call = call))
  )
  text <- path_text(text)
  pt$symbol <- NULL

  # Labels of the nodes
  own <- c(
    stats::setNames(
      ifelse(m$l1 == "1", "1~1~", paste0(gsub(":", " \u00d7 ", m$l1, fixed = TRUE), "~*ij*~")),
      from_l1
    ),
    stats::setNames(
      ifelse(m$l2 == "1", "1~2~", paste0(gsub(":", " \u00d7 ", m$l2, fixed = TRUE), "~*j*~")),
      from_l2
    )[used_l2],
    stats::setNames(paste0(y, "~*ij*~"), y),
    stats::setNames(paste0("*&beta;*~", p, "*j*~"), coef_id(m$l1))[has_node]
  )
  is_named <- c(m$l1, m$l2, y)
  given <- path_node_labels(
    labels,
    if (is.character(labels)) names(own) else intersect(names(own), is_named),
    call = call
  )
  # a label that a function did not change keeps its subscript
  given <- given[given != names(given)]
  own[names(given)] <- given

  # Where the nodes go: level-1 predictors in a column, the outcome to
  # their right, and level-2 predictors in a row above
  n1 <- length(m$l1)
  size <- \(o) c((o@point_at(degree(0)) - o@center)@r, (o@point_at(degree(90)) - o@center)@r)
  half <- pmax(size(observed(center = ob_point(0, 0), id = "a")), 1)
  row_gap <- if (is.null(row_sep$spacing)) (row_sep$sep %||% 1.2) + 2 * half[2] else row_sep$spacing
  wide <- 7 + 2.6 * n1
  width <- if (is.null(column_sep$spacing)) {
    (column_sep$sep %||% (wide - 2)) + 2 * half[1]
  } else {
    column_sep$spacing
  }
  rows <- -(seq_len(n1) - 1) * row_gap
  l2 <- from_l2[used_l2]
  n2 <- length(l2)
  top <- row_gap + 0.8
  l2_x <- width * if (n2 < 2) rep(5 / wide, n2) else seq(5 / wide, 1, length.out = n2)
  # how far along its path each coefficient is
  along <- (3.6 + 2.3 * (seq_len(n1) - 1)) / wide
  beta <- coef_id(m$l1)[has_node]
  place_at <- \(id, type, rank, x, y) {
    tibble::tibble(id = id, type = type, rank = as.integer(rank), order = seq_along(id), x = x, y = y)
  }
  lay <- rbind(
    place_at(from_l1, ifelse(m$l1 == "1", "intercept", "observed"), 1, rep(0, n1), rows),
    place_at(y, "observed", 2, width, mean(rows)),
    place_at(l2, ifelse(l2 == "1_2", "intercept", "observed"), 3, l2_x, rep(top, n2)),
    place_at(beta, "latent", NA, (width * along)[has_node], (rows + along * (mean(rows) - rows))[has_node])
  )
  make <- function(fn, type) {
    d <- lay[lay$type == type, ]
    if (nrow(d) == 0) {
      return(NULL)
    }
    if (type != "intercept") {
      return(fn(center = ob_point(d$x, d$y), label = unname(own[d$id]), id = d$id))
    }
    # a maker of triangles is given only a label and an id
    bind_or_null(purrr::map(seq_len(nrow(d)), \(i) {
      o <- fn(label = unname(own[d$id[i]]), id = d$id[i])
      nudge(o, ob_point(d$x[i], d$y[i]) - ob_point(o@center@x, o@center@y))
    }))
  }
  betas <- make(latent, "latent")
  if (!is.null(betas) && length(betas@fill) == 0) {
    # hides the path it is on
    betas@fill <- "white"
  }

  # Error nodes: the random effects and the level-1 residual
  errors <- NULL
  with_error <- character(0)
  if (residuals != "none") {
    with_error <- c(coef_id(m$l1[random]), y)
    symbols <- c(paste0("*u*~", p[m$l1[random]], "*j*~"), "*e*~*ij*~")
    # placed beside their variables once those are in the diagram
    errors <- bind_or_null(purrr::map2(with_error, symbols, \(v, s) {
      error(id = paste0("e_", v), label = s)
    }))
  } else {
    gone <- pt$op == "~~"
    pt <- pt[!gone, ]
    text <- text[!gone]
  }
  side <- stats::setNames(as.list(ifelse(with_error == y, 0, 225)), with_error)

  # Recipes
  ids <- paste(pt$lhs, pt$op, pt$rhs)
  recipes <- purrr::map(seq_len(nrow(pt)), \(i) {
    lhs <- pt$lhs[i]
    rhs <- pt$rhs[i]
    out <- list(
      maker = "path",
      role = "regression",
      vars = c(rhs, lhs),
      args = list(label = edge_label(text[i]), id = ids[i]),
      settings = list(),
      straight = TRUE
    )
    if (pt$op[i] == "~~") {
      out$straight <- NULL
      out$on_error <- TRUE
      if (lhs == rhs) {
        out$maker <- out$role <- "variance"
        out$vars <- lhs
        # the label is placed by path_geometry()
        out$args$label <- text[i]
        out$args$looseness <- 1.9
      } else {
        out$maker <- out$role <- "covariance"
        out$vars <- c(lhs, rhs)
        out$apart <- abs(match(lhs, with_error) - match(rhs, with_error))
      }
    } else if (lhs == y) {
      k <- match(rhs, from_l1)
      if (has_node[k]) {
        out$rider <- coef_id(m$l1[k])
        out$rides <- along[k]
      } else if (S7::S7_inherits(out$args$label, ob_label)) {
        out$args$label@position <- 0.3
      }
    } else {
      out$level <- 2
    }
    out
  })
  names(recipes) <- ids
  for (v in with_error) {
    id <- paste0("e_", v, " -> ", v)
    recipes[[id]] <- list(
      maker = "path", role = "error", vars = v,
      args = list(label = character(0), id = id), settings = list()
    )
  }

  list(
    observed = make(observed, "observed"),
    latent = betas,
    intercepts = make(intercept, "intercept"),
    errors = errors,
    layout = lay,
    data = as.data.frame(pt),
    recipes = recipes,
    outward = stats::setNames(as.list(rep(0, nrow(lay))), lay$id),
    error_where = side,
    error_sep = stats::setNames(as.numeric(ifelse(with_error == y, 0.9, 0.8)), with_error) |>
      multilevel_error_sep(error_sep$sep),
    error_spacing = stats::setNames(
      rep(error_sep$spacing %||% NA_real_, length(with_error)),
      with_error
    )
  )
}

multilevel_error_sep <- function(sep, given) {
  if (!is.null(given)) {
    sep[] <- given
  }
  sep
}

#' Draw the connectors of a new multilevel diagram: the level-1 paths, which
#' carry the coefficients, and then what is attached to those
#' @keywords internal
#' @noRd
multilevel_connect <- function(x) {
  for (v in names(x@error_sep)) {
    x@errors[paste0("e_", v)] <- path_place_error(x, v)
  }
  recipes <- x@recipes
  y <- recipes[[1]]$vars[2]
  is_l1 <- vapply(recipes, \(r) r$role == "regression" && r$vars[2] == y, logical(1))
  # the arrows to the coefficients wait until those are in place, because
  # their labels go where there is room
  x@recipes <- recipes[is_l1]
  x <- path_rebuild(x, names(recipes)[is_l1])
  x@recipes <- recipes
  x <- multilevel_spread_labels(x, rebuild = FALSE)
  path_rebuild(x, names(recipes)[!is_l1])
}

#' Put the labels of the arrows from the level-2 variables where there is
#' room for them, when the diagram is made and when nodes move
#'
#' The positions are kept in the arguments of the recipes, so one given with
#' `restyle(labels_of(...), position = )` wins.
#' @keywords internal
#' @noRd
multilevel_spread_labels <- function(x, rebuild = TRUE) {
  recipes <- x@recipes
  straight <- vapply(recipes, \(r) isTRUE(r$straight), logical(1))
  if (!any(straight)) {
    return(x)
  }
  is_l2 <- vapply(recipes, \(r) isTRUE(r$level == 2), logical(1))
  ends <- \(r) {
    k <- match(r$vars, x@layout$id)
    cbind(x@layout$x[k], x@layout$y[k])
  }
  spots <- multilevel_label_spots(
    lapply(recipes[is_l2], ends),
    lapply(recipes[straight & !is_l2], ends)
  )
  changed <- character(0)
  for (i in seq_along(spots)) {
    k <- which(is_l2)[i]
    lb <- recipes[[k]]$args$label
    if (S7::S7_inherits(lb, ob_label) && !isTRUE(lb@position == spots[i])) {
      recipes[[k]]$args$label@position <- spots[i]
      changed <- c(changed, names(recipes)[k])
    }
  }
  x@recipes <- recipes
  if (rebuild && length(changed) > 0) {
    x <- path_rebuild(x, changed)
  }
  x
}

#' Where along each arrow its label goes: as far as it can be from the
#' other arrows and the labels already placed
#'
#' Labels are wider than tall, so distances up and down count double.
#' @param ends for each arrow, a matrix with a row for each end
#' @param others the ends of other lines
#' @keywords internal
#' @noRd
multilevel_label_spots <- function(ends, others = list(), tries = seq(0.25, 0.75, by = 0.05)) {
  wide <- \(e) cbind(e[, 1], 2 * e[, 2])
  ends <- lapply(ends, wide)
  others <- lapply(others, wide)
  at <- \(e, t) e[1, ] + t * (e[2, ] - e[1, ])
  gap <- \(p, e) {
    d <- e[2, ] - e[1, ]
    t <- min(max(sum((p - e[1, ]) * d) / sum(d^2), 0), 1)
    sqrt(sum((p - at(e, t))^2))
  }
  out <- rep(0.5, length(ends))
  placed <- list()
  for (k in seq_along(ends)) {
    room <- vapply(tries, \(t) {
      p <- at(ends[[k]], t)
      # past a point, more room does not matter, and nearer the middle is
      # better
      room <- min(1.4, vapply(c(ends[-k], others), \(e) gap(p, e), numeric(1)))
      # labels must not overlap, even if that puts one near another arrow
      apart <- min(2, vapply(placed, \(q) sqrt(sum((p - q)^2)), numeric(1)))
      room + 2 * apart - 0.2 * abs(t - 0.45)
    }, numeric(1))
    out[k] <- tries[which.max(room)]
    placed <- c(placed, list(at(ends[[k]], out[k])))
  }
  out
}

#' The ends of a covariance of two random effects, as arguments of its maker
#'
#' It curves below and left of the line between them. The farther apart the
#' two are among the random effects, the wider it curves, so that it goes
#' around the covariances of those between them.
#' @keywords internal
#' @noRd
multilevel_covariance <- function(x, r) {
  a <- path_node(x, paste0("e_", r$vars[1]))
  b <- path_node(x, paste0("e_", r$vars[2]))
  d <- atan2(b@center@y - a@center@y, b@center@x - a@center@x) * 180 / pi
  wider <- (r$apart %||% 1) - 1
  out <- list(
    x = b@point_at(degree(d - 140 + 15 * wider)),
    y = a@point_at(degree(d - 50 - 25 * wider))
  )
  if (wider > 0) {
    out$bend <- 10 * wider
  }
  out
}

# Coefficients on their paths ----

# TRUE while path_set_riders() moves nodes, so that they are not taken for
# nodes that were moved by hand
path_riding <- new.env(parent = emptyenv())

#' Put the nodes that ride on the paths `ids` back on them
#' @keywords internal
#' @noRd
path_set_riders <- function(x, ids) {
  carried <- Filter(\(r) !is.null(r$rider), x@recipes[intersect(ids, names(x@recipes))])
  if (length(carried) == 0) {
    return(x)
  }
  moved <- list()
  for (id in names(carried)) {
    r <- carried[[id]]
    node <- x@latent[r$rider]
    to <- path_connector_object(x, id)@midpoint(r$rides)
    if (max(abs(c(to@x - node@center@x, to@y - node@center@y))) > 1e-9) {
      node@center <- ob_point(to@x, to@y)
      moved[[r$rider]] <- node
    }
  }
  if (length(moved) == 0) {
    return(x)
  }
  outer <- path_riding$on
  path_riding$on <- TRUE
  on.exit(path_riding$on <- outer)
  path_set_nodes(x, moved)
}

#' Let go of the coefficients that were moved by hand to where their paths
#' do not go: one that is moved without both ends of its path stays where it
#' was put
#' @keywords internal
#' @noRd
path_free_riders <- function(x, ids) {
  if (isTRUE(path_riding$on)) {
    return(x)
  }
  for (id in names(x@recipes)) {
    r <- x@recipes[[id]]
    if (!is.null(r$rider) && r$rider %in% ids && !all(r$vars %in% ids)) {
      x@recipes[[id]]$rider <- NULL
    }
  }
  x
}
