# show_effects() ----
#
# The effects that a lavaan model defines (e.g., `indirect := a*b`), listed
# beside its path diagram. `path_defined_effects()` works out what each one is
# when the diagram is made (`@effects`), and `path_place_effects()` writes the
# list and places it when the diagram is added to a plot.

#' List the indirect and other defined effects of a path diagram
#'
#' lavaan can estimate effects made from the labels of paths, such as the
#' indirect effect `indirect := a*b`. `show_effects()` lists them under a
#' diagram made by [ob_path_diagram()], each with its estimate and confidence
#' interval. The kind of estimate is that of the diagram's paths.
#'
#' An effect is named by what its formula says:
#'
#' - The product of the labels of paths that follow one another is an indirect
#'   effect, shown as its chain of variables, joined by arrows.
#' - The sum of all such chains from one variable to another is a total effect
#'   if it includes the direct path, and a total indirect effect if not. A sum
#'   that leaves some out has the name it has in the model.
#' - An effect of paths that a moderator changes (e.g., `(a + aw)*b`) has its
#'   name in the model and its chain.
#' - Any other effect, such as a difference or a ratio, has its name in the
#'   model. If two effects would look the same, both have their names too.
#'
#' Effects can be defined with other effects (e.g., `total := indirect + c`).
#' Variables have the names shown in the diagram.
#'
#' The confidence intervals are the 95% intervals that lavaan gives for the
#' model: for a model fit with `se = "bootstrap"`, those of the bootstrap.
#' There are none for a model that is not fit to data. An effect is only as
#' causal as the design of the study and the assumptions of the model allow.
#'
#' In a model with several groups, each group's diagram lists the effects that
#' use its paths, so a difference between groups is under both.
#'
#' The list is placed when the diagram is added to a plot, so it stays clear
#' of variables that are moved later. It has two parts, in `@effect_labels`:
#' `"effect names"` and `"effect estimates"`.
#' @param x a diagram made by [ob_path_diagram()] from a model that defines
#'   effects with `:=`
#' @param effects names of the effects to list, in order. `NULL` (the default)
#'   lists all of them, and `FALSE` removes the list.
#' @param labels names to show instead: a vector with the names that effects
#'   have in the model (e.g., `c(ind1 = "Through sleep")`), or a function (or
#'   formula) that is given the text of all the names
#' @param ci if `TRUE` (the default), confidence intervals are shown
#' @param where where the list is: `"below"` (the default) or `"above"` the
#'   diagram, or an [`ob_point`] for the middle of its top
#' @param sep distance between the list and the diagram
#' @param ... properties of the list's [`ob_label`]s (e.g., `size = 12` or
#'   `color = "gray30"`)
#' @returns the diagram, with its list. The numbers are in `@effects`: a tibble
#'   with a row for each defined effect and columns `name`, `kind`
#'   (`"indirect"`, `"direct"`, `"total"`, `"total indirect"`, `"conditional"`,
#'   or `"other"`), `route` (the variables it goes through, if it has one
#'   route), `formula`, `est`, `ci.lower`, `ci.upper`, and `estimates` (which
#'   estimates these are, as in [ob_path_diagram()]).
#' @seealso [ob_path_diagram()], [show_variance()], [restyle()]
#' @export
#' @examples
#' model <- "
#' sleep ~ a1*stress
#' mood  ~ a2*stress
#' work  ~ b1*sleep + b2*mood + c*stress
#' ind1  := a1*b1
#' ind2  := a2*b2
#' total := ind1 + ind2 + c
#' "
#' set.seed(1)
#' d <- data.frame(stress = rnorm(200))
#' d$sleep <- -.5 * d$stress + rnorm(200)
#' d$mood <- -.3 * d$stress + rnorm(200)
#' d$work <- .4 * d$sleep + .3 * d$mood + rnorm(200)
#' dg <- ob_path_diagram(lavaan::sem(model, d), residuals = "none")
#'
#' ggdiagram(font_size = 14) + show_effects(dg)
#'
#' # the numbers
#' dg@effects
show_effects <- function(
  x,
  effects = NULL,
  labels = NULL,
  ci = TRUE,
  where = "below",
  sep = 0.5,
  ...
) {
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}."
    )
  }
  if (isFALSE(effects)) {
    return(path_in_groups(x, \(d) {
      d@effect_settings <- list()
      d@effect_labels <- NULL
      d
    }))
  }
  known <- unique(x@effects$name)
  if (length(known) == 0) {
    cli::cli_abort(c(
      "{.arg x} has no defined effects.",
      i = "Label paths in the model, and define effects with the labels (e.g., {.code m ~ a*x}, {.code y ~ b*m}, and {.code indirect := a*b})."
    ))
  }
  if (!is.null(effects) && !is.character(effects)) {
    cli::cli_abort(
      "{.arg effects} must be {.code NULL}, {.code FALSE}, or names of effects, not {.obj_type_friendly {effects}}."
    )
  }
  effects <- unique(effects %||% known)
  bad <- setdiff(effects, known)
  if (length(bad) > 0 || length(effects) == 0) {
    cli::cli_abort(
      "{.arg effects} must be among the effects that the model defines: {.val {known}}."
    )
  }
  if (!is.null(labels) && !is.function(labels) && !rlang::is_formula(labels)) {
    if (!is.character(labels) || !all(names(labels) %in% known) || is.null(names(labels))) {
      cli::cli_abort(c(
        "{.arg labels} must be a function, or text with the names of effects.",
        i = "For example, {.code c({known[1]} = \"Indirect effect\")}. The model defines {.val {known}}."
      ))
    }
  }
  if (!rlang::is_bool(ci)) {
    cli::cli_abort("{.arg ci} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {ci}}.")
  }
  if (S7::S7_inherits(where, ob_point)) {
    if (where@length != 1) {
      cli::cli_abort("{.arg where} must be one point, not {where@length}.")
    }
  } else {
    where <- rlang::arg_match(where, c("below", "above"))
  }
  if (!is.numeric(sep) || length(sep) != 1 || !is.finite(sep)) {
    cli::cli_abort("{.arg sep} must be one number, not {.obj_type_friendly {sep}}.")
  }
  style <- rlang::list2(...)
  takes <- setdiff(S7::prop_names(ob_label("a")), c("label", "center", "id"))
  if (length(style) > 0 && (is.null(names(style)) || !all(names(style) %in% takes))) {
    unknown <- setdiff(names(style) %||% "", takes)
    cli::cli_abort(c(
      "{.arg ...} must be properties of labels, not {.val {unknown}}.",
      i = "Labels ({.cls ob_label}) have properties such as {.arg color}, {.arg size}, and {.arg fontface}."
    ))
  }
  call <- rlang::current_env()
  path_in_groups(x, \(d) {
    d@effect_labels <- NULL
    d@effect_settings <- list(
      effects = effects, labels = labels, ci = ci, where = where, sep = sep
    )
    d <- path_place_effects(d)
    if (!is.null(d@effect_labels)) {
      d@effect_labels <- set_label_props(d@effect_labels, style, call)
    }
    d
  })
}

# Drawing the list ----

# the parts of the list, and how each is lined up
path_effect_ids <- c("effect names", "effect estimates")

#' Write the list of effects again and place it clear of the diagram
#'
#' The list keeps its style, and also its text and place if they were changed
#' with `@` since they were last set here (`effect_settings$made`).
#' @keywords internal
#' @noRd
path_place_effects <- function(x) {
  s <- x@effect_settings
  if (length(s) == 0) {
    return(x)
  }
  d <- x@effects[match(s$effects, x@effects$name, nomatch = 0), ]
  if (nrow(d) == 0) {
    x@effect_labels <- NULL
    return(x)
  }
  rows <- list(path_effect_titles(x, d, s$labels), path_effect_numbers(d, s$ci))
  text <- vapply(rows, paste, character(1), collapse = "<br>")
  center <- path_effect_center(x, rows, s$where, s$sep)
  old <- x@effect_labels
  if (is.null(old)) {
    new <- ob_label(
      text,
      center = center,
      hjust = c(1, 0),
      vjust = if (identical(s$where, "above")) 0 else 1,
      halign = c(1, 0),
      fill = NA,
      id = path_effect_ids
    )
  } else {
    new <- old
    same <- old@label == s$made$text[match(old@id, path_effect_ids)]
    new@label[same] <- text[match(old@id, path_effect_ids)][same]
    if (all(near_equal(old@center@x, s$made$x)) && all(near_equal(old@center@y, s$made$y))) {
      new@center <- center
    }
  }
  # (set apart from the groups, which have lists of their own)
  groups <- x@groups
  x@groups <- list()
  x@effect_labels <- new
  x@groups <- groups
  x@effect_settings$made <- list(text = text, x = center@x, y = center@y)
  x
}

#' The point between the names and the estimates, at the top of the list (or
#' its bottom, above the diagram)
#' @keywords internal
#' @noRd
path_effect_center <- function(x, rows, where, sep) {
  em <- path_em(x@layout)
  wide <- vapply(rows, \(r) max(label_size_estimate(r, em)$width), numeric(1))
  # the names and estimates together are centered
  shift <- (wide[1] - wide[2]) / 2
  if (S7::S7_inherits(where, ob_point)) {
    return(ob_point(where@x + shift, where@y))
  }
  xy <- path_drawn_extent(x, em)
  ob_point(
    mean(xy$x) + shift,
    if (where == "below") xy$y[1] - sep else xy$y[2] + sep
  )
}

#' The ranges of `x` and `y` of all that a path diagram draws, with the
#' labels of its connectors
#' @keywords internal
#' @noRd
path_drawn_extent <- function(x, em) {
  parts <- list(
    x@observed, x@latent, x@composites, x@errors, x@intercepts, x@paths, x@variances, x@covariances
  )
  objects <- unlist(lapply(parts, part_objects))
  is_curve <- vapply(objects, S7::S7_inherits, logical(1), class = ob_bezier)
  curves <- unlist(lapply(objects[is_curve], \(o) lapply(o@p, bezier_curve)), recursive = FALSE)
  edges <- c(outline_edges(objects[!is_curve]), curves)
  labels <- unlist(lapply(c("paths", "variances", "covariances"), \(p) {
    lapply(part_objects(S7::prop(x, p)), \(o) if (S7::prop_exists(o, "label")) o@label)
  }))
  labels <- Filter(\(l) S7::S7_inherits(l, ob_label), c(labels, list(x@error_labels, x@corner_labels)))
  boxes <- lapply(labels, \(l) {
    size <- label_size_estimate(as.character(l@label), em)
    left <- l@center@x - l@hjust * size$width
    low <- l@center@y - l@vjust * size$height
    list(x = c(left, left + size$width), y = c(low, low + size$height))
  })
  # (and the bands behind the levels of a two-level model)
  bands <- lapply(part_objects(x@bands), \(b) {
    list(x = b@center@x + c(-1, 1) * b@width / 2, y = b@center@y + c(-1, 1) * b@height / 2)
  })
  all <- c(edges, boxes, bands)
  list(
    x = range(unlist(lapply(all, \(e) e$x)), finite = TRUE),
    y = range(unlist(lapply(all, \(e) e$y)), finite = TRUE)
  )
}

#' Points along a Bézier curve, from its control points
#'
#' (`ob_bezier`'s own `midpoint()` makes an object for each point, which is
#' too slow to do whenever a diagram is drawn)
#' @keywords internal
#' @noRd
bezier_curve <- function(p, n = 41) {
  k <- p@length - 1
  t <- seq(0, 1, length.out = n)
  weight <- vapply(0:k, \(i) choose(k, i) * t^i * (1 - t)^(k - i), numeric(n))
  list(x = c(weight %*% p@x), y = c(weight %*% p@y))
}

#' What each effect is called in the list
#' @param d rows of `@effects`
#' @keywords internal
#' @noRd
path_effect_titles <- function(x, d, labels = NULL) {
  shown <- list()
  for (part in c("observed", "latent", "composites")) {
    for (o in part_objects(S7::prop(x, part))) {
      if (S7::S7_inherits(o@label, ob_label) && isTRUE(nzchar(o@label@label))) {
        shown[[o@id]] <- gsub("\\s*(<br ?/?>|\n)\\s*", " ", o@label@label)
      }
    }
  }
  spell <- \(route) {
    v <- strsplit(route, " -> ", fixed = TRUE)[[1]]
    v <- vapply(v, \(i) {
      if (!is.null(shown[[i]])) {
        return(shown[[i]])
      }
      # a product has the names of its variables
      each <- strsplit(i, ":", fixed = TRUE)[[1]]
      paste(vapply(each, \(j) shown[[j]] %||% j, character(1)), collapse = " \u00d7 ")
    }, character(1))
    paste(v, collapse = " \u2192 ")
  }
  route <- vapply(d$route, \(r) if (is.na(r)) "" else spell(r), character(1))
  out <- ifelse(
    d$kind == "other", d$name,
    ifelse(
      d$kind == "indirect", route,
      ifelse(
        d$kind == "conditional", paste0(d$name, ", ", route),
        paste0(toupper(substr(d$kind, 1, 1)), substring(d$kind, 2), ", ", route)
      )
    )
  )
  # effects that would look the same, and those with the route of an effect
  # at some value of a moderator, have their names
  twice <- out %in% out[duplicated(out)] |
    (d$kind == "indirect" & route %in% route[d$kind == "conditional"])
  out[twice] <- paste0(d$name[twice], ", ", route[twice])
  if (is.character(labels)) {
    k <- d$name %in% names(labels)
    out[k] <- unname(labels[d$name[k]])
  } else if (!is.null(labels)) {
    out <- as.character(rlang::as_function(labels)(out))
    if (length(out) != nrow(d)) {
      cli::cli_abort("{.arg labels} must give one name for each of {nrow(d)} effect{?s}, not {length(out)}.")
    }
  }
  out
}

#' The estimates of effects, with intervals, as text
#' @keywords internal
#' @noRd
path_effect_numbers <- function(d, ci = TRUE) {
  number <- \(v) {
    accuracy <- 10^-diagram_option("decimals")
    out <- if (d$estimates[1] != "est") {
      round_probability(round(v, 10), accuracy = accuracy, round_zero_one = FALSE)
    } else {
      sub("^-", "\u2212", scales::number(v, accuracy = accuracy))
    }
    out[is.na(v)] <- ""
    out
  }
  est <- number(d$est)
  # an unseen minus sign, so that the numbers line up
  minus <- startsWith(est, "\u2212")
  if (any(minus)) {
    unseen <- "<span style='color:transparent'>\u2212</span>"
    est[!minus & nzchar(est)] <- paste0(unseen, est[!minus & nzchar(est)])
  }
  if (ci) {
    has_ci <- !is.na(d$ci.lower) & !is.na(d$ci.upper)
    est[has_ci] <- paste0(est, " [", number(d$ci.lower), ", ", number(d$ci.upper), "]")[has_ci]
  }
  est
}

# What a defined effect is ----

#' The effects that a model defines, for `@effects`
#' @param model as given to ob_path_diagram()
#' @param data the diagram's parameter table, which has the values of
#'   coefficients written in syntax
#' @param kind the diagram's estimates, from path_estimate_kind()
#' @param groups for a model with several groups, their names: the result is
#'   then a list with a table for each, and one of all the effects
#' @keywords internal
#' @noRd
path_defined_effects <- function(model, data, kind, groups = NULL) {
  none <- tibble::tibble(
    name = character(0), kind = character(0), route = character(0),
    formula = character(0), est = numeric(0), ci.lower = numeric(0), ci.upper = numeric(0),
    estimates = character(0)
  )
  empty <- if (is.null(groups)) none else list(all = none, each = rep(list(none), length(groups)))
  pt <- if (inherits(model, "lavaan")) {
    lavaan::parTable(model)
  } else if (is.character(model)) {
    # (it was read without error before, and gave its warnings then)
    suppressWarnings(lavaan::lavaanify(paste(model, collapse = "\n")))
  } else {
    model
  }
  pt <- as.data.frame(pt)
  own <- pt[pt$op == ":=", , drop = FALSE]
  if (nrow(own) == 0) {
    return(empty)
  }
  if (kind == "none") {
    kind <- if ("std.all" %in% names(data)) "std.all" else "est"
  }
  formulas <- stats::setNames(lapply(own$rhs, str2lang), own$lhs)
  others <- \(n) formulas[names(formulas) != n]
  terms <- lapply(stats::setNames(own$lhs, own$lhs), \(n) effect_terms(formulas[[n]], others(n)))
  numbers <- path_effect_values(model, own, terms, data, kind)
  table <- function(rows) {
    paths <- effect_paths(rows)
    what <- lapply(terms, effect_kind, paths = paths)
    tibble::tibble(
      name = own$lhs,
      kind = vapply(what, \(w) w$kind, character(1), USE.NAMES = FALSE),
      route = vapply(what, \(w) w$route, character(1), USE.NAMES = FALSE),
      formula = own$rhs,
      !!!numbers,
      estimates = !!kind
    )
  }
  if (is.null(groups)) {
    return(table(pt))
  }
  ids <- setdiff(unique(pt$group[pt$op %in% c(path_directed_ops, "~~", "~1")]), c(0, "", NA))
  labels <- lapply(ids, \(g) unlist(pt[pt$group %in% g, intersect(c("label", "plabel"), names(pt))]))
  uses <- lapply(formulas, \(f) effect_names(f, formulas))
  # the groups with all of an effect's paths, or else those with any of them
  # (a difference between groups), or else every group
  uses <- lapply(uses, setdiff, y = names(formulas))
  has <- \(f) {
    matrix(unlist(lapply(labels, \(l) vapply(uses, \(u) f(u %in% l), logical(1)))), length(uses))
  }
  in_group <- has(all)
  for (more in list(has(any), !in_group | TRUE)) {
    k <- rowSums(in_group) == 0
    in_group[k, ] <- more[k, ]
  }
  each <- lapply(ids, \(g) table(pt[pt$group %in% g, , drop = FALSE]))
  # in one diagram of all the groups, an effect is what it is in the first
  # group where it can be told
  all <- each[[1]]
  for (d in each[-1]) {
    k <- all$kind == "other" & d$kind != "other"
    all[k, c("kind", "route")] <- d[k, c("kind", "route")]
  }
  list(all = all, each = lapply(seq_along(ids), \(i) each[[i]][in_group[, i], ]))
}

#' The estimates of defined effects and their intervals
#' @keywords internal
#' @noRd
path_effect_values <- function(model, own, terms, data, kind) {
  pick <- function(d, est) {
    d <- d[match(own$lhs, ifelse(d$op == ":=", d$lhs, NA)), ]
    get <- \(col) if (is.null(d[[col]])) rep(NA_real_, nrow(own)) else as.numeric(d[[col]])
    # intervals in a table are those of its unstandardized estimates
    has_ci <- est %in% c("est", "est.std")
    list(
      est = get(est),
      ci.lower = if (has_ci) get("ci.lower") else rep(NA_real_, nrow(own)),
      ci.upper = if (has_ci) get("ci.upper") else rep(NA_real_, nrow(own))
    )
  }
  if (inherits(model, "lavaan")) {
    found <- tryCatch(
      if (kind == "est") {
        pick(as.data.frame(lavaan::parameterEstimates(model)), "est")
      } else {
        type <- if (kind == "std.lv") "std.lv" else "std.all"
        pick(as.data.frame(lavaan::standardizedSolution(model, type = type)), "est.std")
      },
      error = \(e) NULL
    )
    return(found %||% pick(as.data.frame(lavaan::parTable(model)), "none"))
  }
  if (!is.character(model)) {
    return(pick(model, kind))
  }
  # syntax with coefficients
  value <- \(by) prod(as.numeric(data[[kind]])[match(by, data$label)])
  est <- vapply(terms, \(t) {
    if (is.null(t) || is.null(data[[kind]]) || is.null(data$label)) {
      return(NA_real_)
    }
    sum(vapply(t, \(s) s$k * value(s$by), numeric(1)))
  }, numeric(1), USE.NAMES = FALSE)
  list(est = est, ci.lower = rep(NA_real_, nrow(own)), ci.upper = rep(NA_real_, nrow(own)))
}

#' The names in a formula, with those of the effects that it uses
#' @keywords internal
#' @noRd
effect_names <- function(f, formulas) {
  v <- all.vars(f)
  repeat {
    more <- setdiff(unlist(lapply(formulas[intersect(v, names(formulas))], all.vars)), v)
    if (length(more) == 0) {
      return(v)
    }
    v <- c(v, more)
  }
}

#' A formula as a sum of products of labels
#' @param e an expression
#' @param defined expressions of the other effects, by name
#' @returns a list of terms, each with a number (`k`) and the labels it
#'   multiplies (`by`, sorted); `NULL` if the formula is anything else
#' @keywords internal
#' @noRd
effect_terms <- function(e, defined = list()) {
  constant <- \(k) list(list(k = k, by = character(0)))
  is_constant <- \(t) length(t) == 1 && length(t[[1]]$by) == 0
  combine <- function(terms) {
    if (length(terms) == 0) {
      return(list())
    }
    key <- vapply(terms, \(t) paste(t$by, collapse = "*"), character(1))
    out <- lapply(split(terms, factor(key, unique(key))), \(s) {
      list(k = sum(vapply(s, \(t) t$k, numeric(1))), by = s[[1]]$by)
    })
    unname(Filter(\(t) t$k != 0, out))
  }
  times <- function(a, b) {
    combine(unlist(lapply(a, \(s) {
      lapply(b, \(t) list(k = s$k * t$k, by = sort(c(s$by, t$by))))
    }), recursive = FALSE))
  }
  if (is.numeric(e)) {
    return(if (e == 0) list() else constant(e))
  }
  if (is.name(e)) {
    v <- as.character(e)
    if (!is.null(defined[[v]])) {
      return(effect_terms(defined[[v]], defined[names(defined) != v]))
    }
    return(list(list(k = 1, by = v)))
  }
  f <- if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
  if (!(f %in% c("(", "+", "-", "*", "/", "^"))) {
    return(NULL)
  }
  a <- lapply(as.list(e)[-1], effect_terms, defined = defined)
  if (any(vapply(a, is.null, logical(1)))) {
    return(NULL)
  }
  last <- a[[length(a)]]
  switch(
    f,
    "(" = last,
    "+" = combine(unlist(a, recursive = FALSE)),
    "-" = combine(c(if (length(a) == 2) a[[1]], times(constant(-1), last))),
    "*" = times(a[[1]], a[[2]]),
    "/" = if (is_constant(last)) times(a[[1]], constant(1 / last[[1]]$k)),
    "^" = if (is_constant(last) && last[[1]]$k %in% 1:5) {
      Reduce(times, rep(a[1], last[[1]]$k))
    }
  )
}

#' The directed paths of a parameter table: `from`, `to`, and their labels
#' @keywords internal
#' @noRd
effect_paths <- function(pt) {
  text <- \(col) {
    v <- if (is.null(pt[[col]])) rep("", nrow(pt)) else as.character(pt[[col]])
    ifelse(is.na(v), "", v)
  }
  loading <- pt$op == "=~"
  d <- data.frame(
    from = ifelse(loading, pt$lhs, pt$rhs),
    to = ifelse(loading, pt$rhs, pt$lhs),
    label = ifelse(nzchar(text("label")), text("label"), text("plabel"))
  )
  d[pt$op %in% path_directed_ops, ]
}

# the variables of products (`x:w`)
product_parts <- function(v) strsplit(v, ":", fixed = TRUE)[[1]]
is_product <- function(v) grepl(":", v, fixed = TRUE)

#' The variables that a product of labels runs through, first to last
#'
#' A product `m:w` continues a path that ends at `m`. Several paths can have
#' one label (they are held equal), so each is tried.
#' @returns `NULL` if the paths do not make one chain
#' @keywords internal
#' @noRd
effect_chain <- function(by, paths) {
  use <- lapply(by, \(l) which(paths$label == l))
  if (length(by) == 0 || any(lengths(use) == 0) || prod(lengths(use)) > 500) {
    return(NULL)
  }
  tries <- expand.grid(use)
  found <- lapply(seq_len(nrow(tries)), \(i) {
    p <- paths[unlist(tries[i, ]), ]
    inner <- vapply(p$from, \(v) {
      k <- intersect(product_parts(v), p$to)
      if (length(k) == 1) k else v
    }, character(1), USE.NAMES = FALSE)
    if (anyDuplicated(inner) || anyDuplicated(p$to)) {
      return(NULL)
    }
    start <- setdiff(inner, p$to)
    if (length(start) != 1) {
      return(NULL)
    }
    v <- start
    while (length(v) <= nrow(p)) {
      v <- c(v, p$to[match(v[length(v)], inner)])
    }
    list(route = v, moderated = any(is_product(p$from)))
  })
  found <- unique(Filter(Negate(is.null), found))
  if (length(found) == 1) found[[1]]
}

#' Whether a moderator changes any of the paths along a route
#' @keywords internal
#' @noRd
effect_moderated <- function(route, paths) {
  products <- paths[is_product(paths$from), ]
  any(vapply(seq_along(route)[-1], \(i) {
    any(vapply(products$from[products$to == route[i]], \(v) route[i - 1] %in% product_parts(v), logical(1)))
  }, logical(1)))
}

#' Every route from one variable to another that visits none twice
#' @returns `NULL` if a loop is on the way, or there are too many to list
#' @keywords internal
#' @noRd
effect_routes <- function(from, to, paths) {
  onward <- split(paths$to, paths$from)
  reach <- function(v, onward) {
    seen <- character(0)
    while (length(v) > 0) {
      seen <- union(seen, v)
      v <- setdiff(unlist(onward[intersect(v, names(onward))]), seen)
    }
    seen
  }
  between <- intersect(reach(from, onward), reach(to, split(paths$from, paths$to)))
  onward <- lapply(onward, intersect, y = between)
  loops <- vapply(between, \(v) v %in% reach(onward[[v]], onward), logical(1))
  if (any(loops)) {
    return(NULL)
  }
  found <- list()
  open <- list(from)
  while (length(open) > 0) {
    route <- open[[1]]
    open <- open[-1]
    end <- route[length(route)]
    if (end == to) {
      found <- c(found, list(route))
    } else {
      open <- c(open, lapply(onward[[end]], \(v) c(route, v)))
    }
    if (length(found) + length(open) > 500) {
      return(NULL)
    }
  }
  found
}

#' What kind of effect a sum of products is
#' @param terms from effect_terms()
#' @param paths from effect_paths()
#' @returns a list with its `kind` and its `route`
#' @keywords internal
#' @noRd
effect_kind <- function(terms, paths) {
  other <- list(kind = "other", route = NA_character_)
  chains <- lapply(terms, \(t) effect_chain(t$by, paths))
  if (length(chains) == 0 || any(vapply(chains, is.null, logical(1)))) {
    return(other)
  }
  k <- vapply(terms, \(t) t$k, numeric(1))
  routes <- lapply(chains, \(ch) ch$route)
  # `x:w` is how much `w` changes the effect of `x`
  plain <- unique(lapply(routes, \(v) c(product_parts(v[1])[1], v[-1])))
  from <- vapply(plain, \(v) v[1], character(1))
  to <- vapply(plain, \(v) v[length(v)], character(1))
  if (length(unique(from)) > 1 || length(unique(to)) > 1) {
    return(other)
  }
  spell <- \(v) paste(v, collapse = " -> ")
  moderated <- any(vapply(chains, \(ch) ch$moderated, logical(1)))
  if (length(plain) == 1) {
    route <- spell(if (length(routes) == 1) routes[[1]] else plain[[1]])
    if (moderated || (k[1] == 1 && effect_moderated(plain[[1]], paths))) {
      return(list(kind = "conditional", route = route))
    }
    if (k[1] != 1) {
      return(other)
    }
    return(list(kind = if (length(plain[[1]]) > 2) "indirect" else "direct", route = route))
  }
  # a total has every route, once
  every <- effect_routes(from[1], to[1], paths)
  changed <- moderated || any(vapply(every, effect_moderated, logical(1), paths = paths))
  if (is.null(every) || changed || any(k != 1)) {
    return(other)
  }
  every <- vapply(every, spell, character(1))
  given <- vapply(plain, spell, character(1))
  direct <- spell(c(from[1], to[1]))
  kind <- if (setequal(given, every)) {
    if (direct %in% every) "total" else "total indirect"
  } else if (setequal(given, setdiff(every, direct))) {
    "total indirect"
  } else {
    return(other)
  }
  list(kind = kind, route = direct)
}
