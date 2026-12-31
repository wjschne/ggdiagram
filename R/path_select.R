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
#' * `indicators_of(x)`: the indicators of latent variables or composites `x`.
#' * `factors_of(x)`: the latent variables that indicators `x` load on, and
#'   the composites that they make up.
#' * `predictors_of(x)`: the variables with a regression path to `x`.
#' * `outcomes_of(x)`: the variables with a regression path from `x`.
#'
#' Connectors:
#'
#' * `loadings_of(x)`: the loadings of latent variables `x`, or the weights
#'   of composites (their own,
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
#' * `significant_paths()`, `nonsignificant_paths()`: the loadings,
#'   regressions, and arrows of moderators with a p-value below `level`, or
#'   not below it. See the section on significance.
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
#' Labels (in [restyle()] and [omit()]):
#'
#' * `labels_of(x)`: the labels of the variables, connectors, or error
#'   nodes `x`, as other selectors give them (e.g.,
#'   `labels_of(loadings_of("visual"))`). It is the same as adding
#'   `" label"` to each. [omit()] removes the labels of connectors and
#'   error nodes, but not those of variables.
#'
#' Instead of names, any selector takes the keywords `"latent"`, `"composites"`,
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
#'
#' @section Significance:
#' The keywords `"significant"` and `"nonsignificant"` of [restyle()] and
#' [omit()] choose the same paths as `significant_paths()` and
#' `nonsignificant_paths()` with a `level` of .05, and `"nonsignificant
#' labels"` chooses their labels. The p-values are those in the model's
#' parameter table, which are the ones that `signif = TRUE` marks with stars
#' in [ob_path_diagram()]. In a lavaan fit, they are those of the
#' unstandardized estimates. A parameter without one (e.g., a loading fixed
#' at 1) is in neither set. In a diagram with several groups, paths are chosen
#' in each group by its own p-values. It is an error to choose by
#' significance if the diagram has no p-values, as with model syntax, a
#' model fitted with lme4, or `groups = "combined"`.
#'
#' Paths on different sides of .05 may not differ from each other (Gelman &
#' Stern, 2006), so the estimates and their precision say more than two kinds
#' of lines do. If nonsignificant paths are styled or left out, say so in the
#' figure's note.
#'
#' Gelman, A., & Stern, H. (2006). The difference between "significant" and
#' "not significant" is not itself statistically significant. *The American
#' Statistician, 60*(4), 328--331. \doi{10.1198/000313006X152649}
#' @param x names of variables or error nodes in the diagram, the keywords
#'   `"latent"`, `"composites"`, `"observed"`, `"error nodes"`, and `"nodes"` (variables and
#'   error nodes), or `NULL` (the default) for all variables. For
#'   `labels_of()`, names of variables, keywords, or ids of parts, which it
#'   needs.
#' @param primary `NULL` (the default) for all loadings, `TRUE` for primary
#'   loadings only, or `FALSE` for cross-loadings only
#' @param residual `NULL` (the default) for all variances, `TRUE` for
#'   residual variances only, or `FALSE` for the variances of variables
#'   without predictors only
#' @param level a number between 0 and 1. Paths with p-values below it are
#'   significant.
#' @param covariances if `TRUE`, covariances are chosen too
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
significant_paths <- function(level = 0.05, covariances = FALSE) {
  path_selector_outside("significant_paths")
}

#' @rdname path_selectors
#' @export
nonsignificant_paths <- function(level = 0.05, covariances = FALSE) {
  path_selector_outside("nonsignificant_paths")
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
    composites = vars[x@layout$type == "composite"],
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
    if (r$role == "error") NA_character_ else path_arrow_vars(r)[1]
  }, character(1))
  to <- vapply(recipes, \(r) path_arrow_vars(r)[length(r$vars)], character(1))
  first <- vapply(recipes, \(r) r$vars[1], character(1))
  ld <- pt[pt$op %in% path_indicator_ops, , drop = FALSE]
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
      ids <- paste(ld$lhs, ld$op, ld$rhs)[keep & (ld$lhs %in% own | ld$rhs %in% onto)]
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
        if (length(beside) > 0) paste0(beside, one_label_mark)
      )
    },
    significant_paths = function(level = 0.05, covariances = FALSE) {
      path_by_significance(x_diagram, TRUE, level, covariances, rlang::call2("significant_paths"))
    },
    nonsignificant_paths = function(level = 0.05, covariances = FALSE) {
      path_by_significance(x_diagram, FALSE, level, covariances, rlang::call2("nonsignificant_paths"))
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
      path_check_significance(x_diagram, x, rlang::call2("labels_of"))
      # the keywords of restyle(), also those of connectors
      node_ids <- path_node_ids(x_diagram)
      x <- expand_keywords(x, c(
        path_connector_keywords(x_diagram),
        list(
          latent = node_ids$latent,
          composites = node_ids$composites,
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
      is_label <- endsWith(x, one_label_mark)
      x[!is_label] <- paste0(x[!is_label], one_label_mark)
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
  x <- path_unread(x)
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
  composites <- x@layout$id[x@layout$type == "composite"]
  is_weight <- vapply(recipes, path_is_weight, logical(1))
  list(
    paths = names(recipes)[roles %in% c("loading", "regression", "moderation", "error")],
    loadings = names(recipes)[roles == "loading" & !is_weight],
    weights = names(recipes)[is_weight],
    regressions = names(recipes)[roles == "regression"],
    moderations = names(recipes)[roles == "moderation"],
    "error paths" = names(recipes)[roles == "error"],
    intercepts = names(recipes)[roles == "intercept"],
    variances = names(recipes)[roles == "variance"],
    "latent variances" = names(recipes)[roles == "variance" & first_var %in% latent],
    "composite variances" = names(recipes)[roles == "variance" & first_var %in% composites],
    "observed variances" = names(recipes)[roles == "variance" & !(first_var %in% c(latent, composites))],
    covariances = names(recipes)[roles == "covariance"],
    "score paths" = names(recipes)[roles == "part"]
  ) |>
    c(path_across_keywords(x), path_model_keywords(x), path_significance_keywords(x))
}

#' The ids chosen by the keywords for significance, in a diagram with p-values
#' @keywords internal
#' @noRd
path_significance_keywords <- function(x) {
  if (!path_has_p(x)) {
    return(list())
  }
  list(
    significant = path_by_significance(x, TRUE),
    nonsignificant = path_by_significance(x, FALSE)
  )
}

#' The parameter tables whose p-values choose paths: the diagram's own, or
#' that of the group whose diagram is being changed (path_in_groups())
#' @keywords internal
#' @noRd
path_p_tables <- function(x) {
  path_known$tables %||% list(x@data)
}

path_has_p <- function(x) {
  any(vapply(path_p_tables(x), \(d) !all(is.na(d[["pvalue"]])), logical(1)))
}

#' Stop if parts are chosen by significance in a diagram without p-values
#' @param id what was chosen: only the keywords for significance matter
#' @keywords internal
#' @noRd
path_check_significance <- function(x, id, call) {
  keys <- c("significant", "nonsignificant")
  if (any(id %in% c(keys, paste(keys, "labels"))) && !path_has_p(x)) {
    path_abort_no_p(call)
  }
}

path_abort_no_p <- function(call) {
  cli::cli_abort(
    c(
      "Paths cannot be chosen by significance, because the diagram has no p-values.",
      i = "They come from a fitted lavaan model, or from the column {.field pvalue} of a parameter table. Model syntax, models fitted with lme4, and diagrams with {.code groups = \"combined\"} have none."
    ),
    class = "ggdiagram_selector_error",
    call = call
  )
}

#' The ids of the paths that are significant, or are not
#'
#' With several tables, these are the paths that are so in every table that
#' has a p-value for them.
#' @keywords internal
#' @noRd
path_by_significance <- function(x, significant, level = 0.05, covariances = FALSE, call = NULL) {
  if (!is.numeric(level) || length(level) != 1 || is.na(level) || level <= 0 || level >= 1) {
    cli::cli_abort(
      "{.arg level} must be a number between 0 and 1, not {.obj_type_friendly {level}}.",
      class = "ggdiagram_selector_error",
      call = call
    )
  }
  if (!rlang::is_bool(covariances)) {
    cli::cli_abort(
      "{.arg covariances} must be {.code TRUE} or {.code FALSE}.",
      class = "ggdiagram_selector_error",
      call = call
    )
  }
  if (!path_has_p(x)) {
    path_abort_no_p(call)
  }
  roles <- c("loading", "regression", "moderation", if (covariances) "covariance")
  ids <- names(Filter(\(r) r$role %in% roles, x@recipes))
  each <- lapply(path_p_tables(x), \(d) {
    # (a covariance can be written in either order)
    k <- match(ids, paste(d$lhs, d$op, d$rhs))
    k <- ifelse(is.na(k), match(ids, paste(d$rhs, d$op, d$lhs)), k)
    p <- (d[["pvalue"]] %||% rep(NA_real_, nrow(d)))[k]
    if (significant) p < level else p >= level
  })
  so <- matrix(unlist(each), nrow = length(ids))
  ids[rowSums(!is.na(so)) > 0 & rowSums(!so, na.rm = TRUE) == 0]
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
#' chosen too. With `omitting` (in omit()), the labels of connectors and the
#' residual variances beside error nodes can be chosen, and an error node
#' stands for its path.
#' @keywords internal
#' @noRd
path_restyle_ids <- function(
  x,
  id,
  nodes = FALSE,
  omitting = FALSE,
  call = rlang::caller_env()
) {
  path_check_significance(x, id, call)
  recipes <- x@recipes
  keywords <- path_connector_keywords(x)
  node_ids <- path_node_ids(x)
  label_ids <- character(0)
  all_nodes <- unlist(node_ids, use.names = FALSE)
  error_lab <- if (is.null(x@error_labels)) character(0) else x@error_labels@id
  if (nodes || omitting) {
    lab <- \(ids) paste0(path_label_mark, ids, recycle0 = TRUE)
    node_label_keywords <- list(
      "latent labels" = lab(node_ids$latent),
      "composite labels" = lab(node_ids$composites),
      "observed labels" = lab(node_ids$observed),
      "node labels" = lab(all_nodes)
    )
    label_keywords <- list(
      "path labels" = lab(keywords$paths),
      "loading labels" = lab(keywords$loadings),
      "weight labels" = lab(keywords$weights),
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
    for (k in intersect(c("missing", "differing", "significant", "nonsignificant"), names(keywords))) {
      label_keywords[[paste(k, "labels")]] <- lab(keywords[[k]])
    }
    if (nodes) {
      label_keywords <- c(node_label_keywords, label_keywords)
      keywords <- c(keywords, list(
        latent = node_ids$latent,
        composites = node_ids$composites,
        observed = node_ids$observed,
        "error nodes" = node_ids$errors,
        "intercept nodes" = node_ids$intercepts,
        nodes = all_nodes
      ))
    }
    label_ids <- unique(c(
      unlist(label_keywords, use.names = FALSE),
      lab(names(recipes))
    ))
    keywords <- c(keywords, label_keywords)
  }
  # the label of one part: its id, then " label" (e.g., "F =~ a label")
  one_label <- function(i) {
    if (!(nodes || omitting) || !endsWith(i, one_label_mark)) {
      return(i)
    }
    part <- substr(i, 1, nchar(i) - nchar(one_label_mark))
    if (part %in% error_lab) {
      paste0(path_error_label_mark, part)
    } else if (part %in% c(names(recipes), if (nodes) all_nodes)) {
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
  # labels of variables, which only restyle() changes
  is_node_label <- omitting & (
    unknown %in% paste0(all_nodes, one_label_mark, recycle0 = TRUE) |
      unknown %in% c("latent labels", "observed labels", "node labels")
  )
  if (any(is_node_label)) {
    cli::cli_abort(
      c(
        "{.arg id} chose labels of variables, {.val {unknown[is_node_label]}}, but only labels of paths, variances, and covariances can be removed.",
        i = "Change the labels of variables with {.fn restyle}."
      ),
      call = call
    )
  }
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg id} has {cli::qty(length(unknown))} {?an id/ids} the diagram does not have: {.val {unknown}}.",
        i = if (nodes) {
          "Paths, variances, and covariances have ids in lavaan syntax (e.g., {.val {names(recipes)[1]}}), and variables have their names (e.g., {.val {unlist(node_ids)[1]}}); the label of one is chosen with its id and {.val {one_label_mark}} (e.g., {.val {paste0(names(recipes)[1], one_label_mark)}}); keywords are {.val {names(keywords)}}."
        } else {
          "Its ids are in lavaan syntax (e.g., {.val {names(recipes)[1]}}); keywords are {.val {names(keywords)}}."
        }
      ),
      call = call
    )
  }
  unique(out)
}
