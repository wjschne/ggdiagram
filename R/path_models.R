# Path diagrams that compare several models ----
#
# A list of models is drawn as a model with several groups is
# (path_groups.R): each model is a group. Two columns of the parameter tables
# say how the models differ: `missing` (a path that this model does not have,
# or fixes at 0, between variables that it does have) and `differs` (a path
# that not every model has). Missing paths stay in the diagrams, dashed.
# `@models` has the titles of the models, named with their names.

#' The parameter tables of a list of models
#'
#' A covariance that a model does not have is not a missing path if the model
#' has a path between the two variables, and the reverse.
#' @param fit_measures names of fit measures, or `NULL`
#' @returns a list like that of path_group_tables(), with `missing` (which
#'   rows are missing paths of each model), and `titles`
#' @keywords internal
#' @noRd
path_model_tables <- function(models, fit_measures = NULL, call = rlang::caller_env()) {
  names <- path_model_names(models, call = call)
  tables <- lapply(names, \(n) path_model_table(models[[match(n, names)]], n, call = call))
  # one type for each variable, as the models share a layout
  latent <- lapply(tables, \(d) unique(d$lhs[d$op %in% path_indicator_ops]))
  composites <- unlist(lapply(tables, \(d) d$lhs[d$op == "<~"]))
  factors <- unlist(lapply(tables, \(d) d$lhs[d$op == "=~"]))
  both <- intersect(composites, factors)
  if (length(both) > 0) {
    cli::cli_abort(
      "The models cannot share a diagram, because {.val {both}} {?is a composite/are composites} in one model and {?a latent variable/latent variables} in another.",
      call = call
    )
  }
  observed <- Map(\(d, l) setdiff(c(d$lhs, d$rhs), c(l, "")), tables, latent)
  both <- intersect(unlist(latent), unlist(observed))
  if (length(both) > 0) {
    cli::cli_abort(
      "The models cannot share a diagram, because {.val {both}} {?is a latent variable/are latent variables} in one model and observed in another.",
      call = call
    )
  }
  key <- \(d) paste(d$lhs, d$op, d$rhs)
  is_path <- \(d) d$op %in% path_directed_ops | (d$op == "~~" & d$lhs != d$rhs)
  tables <- path_same_order(tables)
  # a path that a model fixes at 0 is one that it lacks, if another model
  # has the path
  zero <- lapply(tables, \(d) {
    none <- rep(NA_real_, nrow(d))
    is_path(d) & (d$free %||% none) %in% 0 & abs(d$est %||% d$ustart %||% none) %in% 0
  })
  has <- unique(unlist(Map(\(d, z) key(d)[!z], tables, zero)))
  own <- Map(\(d, z) d[!(z & key(d) %in% has), , drop = FALSE], tables, zero)
  pt <- dplyr::bind_rows(Map(\(d, i) {
    d$group <- rep(i, nrow(d))
    d
  }, own, seq_along(own)))
  # (a row with only zeros is still a place to draw)
  made <- path_align_tables(pt, seq_along(own))
  first <- made$tables[[1]]
  paths <- is_path(first)
  n_with <- Reduce(`+`, made$present)
  missing <- lapply(seq_along(own), \(i) {
    vars <- unique(c(own[[i]]$lhs, own[[i]]$rhs))
    vars <- union(vars, unlist(strsplit(vars, ":", fixed = TRUE)))
    known <- \(v) vapply(strsplit(v, ":", fixed = TRUE), \(s) all(s %in% vars), logical(1))
    # two variables can be joined in another way (by a covariance in one
    # model, and a path in another)
    pair <- \(d) paste(pmin(d$lhs, d$rhs), pmax(d$lhs, d$rhs))
    here <- own[[i]][is_path(own[[i]]), ]
    joined <- ifelse(
      first$op == "~~",
      pair(first) %in% pair(here[here$op != "~~", ]),
      pair(first) %in% pair(here[here$op == "~~", ])
    )
    paths & !made$present[[i]] & !joined & known(first$lhs) & known(first$rhs)
  })
  fixed <- all(vapply(tables, \(d) isTRUE(attr(d, "fixed_coefficients")), logical(1)))
  made$tables <- Map(\(d, m) {
    d$missing <- m
    d$differs <- paths & n_with < length(own)
    attr(d, "fixed_coefficients") <- if (fixed) TRUE
    d
  }, made$tables, missing)
  measures <- path_fit_text(models, names, fit_measures, call = call)
  list(
    tables = made$tables,
    # a missing path is drawn, so it is not removed
    present = Map(`|`, made$present, missing),
    missing = missing,
    names = names,
    titles = stats::setNames(paste0(names, ifelse(nzchar(measures), "\n", ""), measures), names),
    model = models
  )
}

path_model_names <- function(models, call) {
  names <- names(models) %||% rep("", length(models))
  names[is.na(names)] <- ""
  blank <- !nzchar(names)
  names[blank] <- paste("Model", seq_along(models))[blank]
  if (anyDuplicated(names)) {
    cli::cli_abort(
      "The models in {.arg model} must have different names. {.val {unique(names[duplicated(names)])}} is used more than once.",
      call = call
    )
  }
  names
}

#' The parameter table of one of several models
#' @keywords internal
#' @noRd
path_model_table <- function(model, name, call) {
  if (inherits(model, "merMod")) {
    cli::cli_abort(
      "{.val {name}} is a multilevel model fitted with lme4. Models drawn together must be lavaan models.",
      call = call
    )
  }
  if (!(is.character(model) || is.data.frame(model) || inherits(model, "lavaan"))) {
    cli::cli_abort(
      "{.val {name}} must be a fitted lavaan model, a parameter table, or lavaan syntax, not {.obj_type_friendly {model}}.",
      call = call
    )
  }
  if (!is.null(path_group_tables(model, call = call))) {
    cli::cli_abort(
      c(
        "{.val {name}} has several groups, so it cannot be drawn with other models.",
        i = "Draw one model with several groups at a time."
      ),
      call = call
    )
  }
  pt <- path_partable(model, call = call)
  fixed <- attr(pt, "fixed_coefficients")
  pt <- dplyr::bind_rows(pt, attr(pt, "intercepts"))
  attr(pt, "intercepts") <- NULL
  # lavaan's own labels (`.p2.`) are not names to show
  if ("label" %in% names(pt)) {
    pt$label[is.na(pt$label) | grepl("^\\.p[0-9]+\\.$", pt$label)] <- ""
  }
  attr(pt, "fixed_coefficients") <- fixed
  pt
}

#' Write each covariance in the order of the first table that has it
#' @keywords internal
#' @noRd
path_same_order <- function(tables) {
  seen <- character(0)
  lapply(tables, \(d) {
    key <- paste(d$lhs, d$op, d$rhs)
    back <- paste(d$rhs, d$op, d$lhs)
    flip <- d$op == "~~" & !(key %in% seen) & back %in% seen
    d[flip, c("lhs", "rhs")] <- d[flip, c("rhs", "lhs")]
    seen <<- union(seen, paste(d$lhs, d$op, d$rhs))
    d
  })
}

#' Fit measures as text (e.g., `"CFI = .95, RMSEA = .04"`), one for each model
#' @keywords internal
#' @noRd
path_fit_text <- function(models, names, fit_measures, call) {
  if (is.null(fit_measures)) {
    return(rep("", length(models)))
  }
  if (!is.character(fit_measures) || length(fit_measures) == 0 || anyNA(fit_measures)) {
    cli::cli_abort(
      "{.arg fit_measures} must be the names of fit measures (e.g., {.val cfi}), not {.obj_type_friendly {fit_measures}}.",
      call = call
    )
  }
  fitted <- vapply(models, inherits, logical(1), what = "lavaan")
  if (!all(fitted)) {
    cli::cli_abort(
      "{.arg fit_measures} needs fitted lavaan models. {.val {names[!fitted]}} {?is/are} not.",
      call = call
    )
  }
  vapply(seq_along(models), \(i) {
    v <- tryCatch(
      lavaan::fitMeasures(models[[i]]),
      error = \(e) {
        cli::cli_abort("lavaan has no fit measures for {.val {names[i]}}.", parent = e, call = call)
      }
    )
    unknown <- setdiff(fit_measures, names(v))
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.arg fit_measures} must be among lavaan's fit measures of {.val {names[i]}}, not {.val {unknown}}.",
          i = "Their names are in {.code names(lavaan::fitMeasures(fit))}."
        ),
        call = call
      )
    }
    paste(vapply(fit_measures, \(m) path_fit_measure(m, v), character(1)), collapse = ", ")
  }, character(1))
}

path_fit_measure <- function(m, v) {
  x <- as.numeric(v[[m]])
  accuracy <- 10^-diagram_option("decimals")
  version <- sub("^[^.]*", "", m)
  base <- sub("\\..*$", "", m)
  if (is.na(x)) {
    return(paste(if (base == "pvalue") "p" else toupper(base), "= NA"))
  }
  plain <- \(x) scales::number(x, accuracy = accuracy, big.mark = ",", style_negative = "minus")
  if (base == "chisq") {
    df <- v[[if (paste0("df", version) %in% names(v)) paste0("df", version) else "df"]]
    # (a mean- and variance-adjusted test can have a fraction)
    df <- if (abs(df - round(df)) < 1e-6) round(df) else plain(df)
    return(paste0("\u03c7\u00b2(", df, ") = ", plain(x)))
  }
  if (base == "pvalue") {
    return(if (x < .001) "p < .001" else paste("p =", round_probability(x, accuracy = .001)))
  }
  if (base %in% c("df", "npar", "ntotal")) {
    return(paste(c(df = "df", npar = "parameters", ntotal = "N")[[base]], "=", plain_count(x, plain)))
  }
  paste(toupper(base), "=", if (abs(x) <= 1) {
    round_probability(round(x, 10), accuracy = accuracy, round_zero_one = FALSE)
  } else {
    plain(x)
  })
}

plain_count <- function(x, plain) {
  if (abs(x - round(x)) < 1e-6) format(round(x), big.mark = ",") else plain(x)
}

#' Draw the paths that a model does not have as dashed lines in a faint color
#' @keywords internal
#' @noRd
path_dash_missing <- function(x) {
  ids <- path_missing_ids(x)
  if (length(ids) == 0) {
    return(x)
  }
  faint <- mix_colors(paper_color(), diagram_option("ink") %||% "black", 0.4)
  path_restyle_chosen(x, ids, list(color = faint, linetype = "22"))
}

path_missing_ids <- function(x) {
  d <- x@data
  intersect(names(x@recipes), paste(d$lhs, d$op, d$rhs)[d$missing %in% TRUE])
}

#' The ids chosen by `"missing"` and `"differing"`, in a diagram of models
#'
#' With several tables (when parts are removed from the diagrams of all the
#' models), these are the paths that are so in every table that has them.
#' @keywords internal
#' @noRd
path_model_keywords <- function(x) {
  tables <- path_p_tables(x)
  tables <- Filter(\(d) !is.null(d$differs), tables)
  if (length(tables) == 0) {
    return(list())
  }
  ids <- names(x@recipes)
  so <- function(f) {
    each <- lapply(tables, \(d) f(d)[match(ids, paste(d$lhs, d$op, d$rhs))])
    m <- matrix(unlist(each), nrow = length(ids))
    ids[rowSums(!is.na(m)) > 0 & rowSums(!m, na.rm = TRUE) == 0]
  }
  list(
    missing = so(\(d) d$missing),
    differing = so(\(d) d$differs & !d$missing)
  )
}

#' What a reader needs to know about a diagram that compares models
#' @keywords internal
#' @noRd
path_model_note <- function(x) {
  models <- x@models
  if (length(models) == 0) {
    return(character(0))
  }
  if (length(x@groups) == 0) {
    titles <- sub("\n(.*)$", " (\\1)", models)
    return(paste0(
      "The models are in this order: ", paste(titles, collapse = " / "), ".",
      if (isTRUE(any(x@data$differs))) " A dash stands for a model without the path."
    ))
  }
  if (any(lengths(lapply(x@groups, path_missing_ids)) > 0)) {
    "A dashed gray path is in another model but not in this one, which fixes it at 0."
  } else {
    character(0)
  }
}
