# Path diagrams of two-level lavaan models ----
#
# Each level of the model (lavaan's `level:` syntax) is laid out as a model of
# its own, by ob_path_diagram(). The two diagrams are then joined into one:
# the between level above, and the within level below. A variable with a part
# at both levels has a node for each part (`y1_B` and `y1_W`), and, between the
# levels, a node for its scores (`y1`) with an arrow from each part.
#
# The geometry of a connector depends on the layout of its own level, so
# path_geometry() and what it calls see only that level (path_level_view()).

# The ends of the names of the two parts of a variable
path_level_suffix <- c(within = "_W", between = "_B")

# The distance between the edges of a variable's scores and of its parts, and
# between neighbors in a row of indicators whose residuals are beside them
path_score_sep <- 1.9
path_score_node_sep <- c(variance = 2.8, error = 3.6, none = 0.6)

# From the row of a variable's parts to that of a level's other variables,
# in a model without latent variables, and how much an arrow that skips a
# part is bent
path_level_row_sep <- 2.6
path_level_bend <- 0.3

# The colors that the bands are tints of, between and within
path_level_colors <- c("#FFBE8C", "#5AAFA0")

# From the between part of the last variable in a row to a random slope, and
# from one slope to the next, which have a mean (and an error node) between them
path_slope_sep <- c(variance = 2.6, error = 3.6, none = 2.6)

# Between neighbors that covary, in a level's row of other variables
path_level_covary_sep <- 2.2

# How much longer the paths of a row are, for the name and the dot of a random
# slope, and where the two are on it
path_slope_room <- 0.9
path_slope_at <- c(name = 0.24, dot = 0.5)

# Room in a band around what is in it, and between two bands
path_band_room <- 0.45

#' The parameter tables of a two-level model
#' @returns `NULL` for other models; otherwise a list: `tables` (`within` and
#'   `between`, with the parts of variables named apart), `shared` (the
#'   variables with a part at both levels), `names` of the levels, `both`,
#'   latent variables with the same name at both levels, and `slopes`, the
#'   random slopes of the within level, which are variables of the other
#' @keywords internal
#' @noRd
path_level_tables <- function(model, call = rlang::caller_env()) {
  if (is.character(model)) {
    tables <- path_level_syntax(model, call = call)
  } else {
    tables <- path_level_fit(model, call = call)
  }
  if (is.null(tables)) {
    return(NULL)
  }
  if (length(tables) != 2) {
    cli::cli_abort(
      "Path diagrams of models with levels must have two levels, not {length(tables)}.",
      call = call
    )
  }
  names <- names(tables)
  if (all(names %in% c("1", "2"))) {
    names <- c("Within", "Between")
  } else {
    names <- paste0(toupper(substr(names, 1, 1)), substring(names, 2))
  }
  names(tables) <- names(names) <- names(path_level_suffix)
  slopes <- path_random_slopes(tables, call = call)
  tables <- path_slope_tables(tables, slopes)
  used <- lapply(tables, \(d) {
    path_variables(d[d$op %in% c(path_directed_ops, "~~"), , drop = FALSE])
  })
  latent <- lapply(tables, \(d) unique(d$lhs[d$op %in% path_indicator_ops]))
  common <- intersect(used$within, used$between)
  both <- common[common %in% unlist(latent)]
  # (also within products, such as `w:x`)
  part <- function(v, k) {
    vapply(strsplit(v, ":", fixed = TRUE), \(p) {
      paste0(p, ifelse(p %in% common, path_level_suffix[[k]], ""), collapse = ":")
    }, character(1))
  }
  if (any(c(paste0(common, "_W"), paste0(common, "_B")) %in% unlist(used))) {
    cli::cli_abort(
      "Names of variables in a two-level model cannot be those of another variable with {.val _W} or {.val _B} added.",
      call = call
    )
  }
  for (k in names(tables)) {
    d <- tables[[k]]
    d$lhs <- part(d$lhs, k)
    d$rhs <- part(d$rhs, k)
    d[c("level", "block", "group")] <- NULL
    rownames(d) <- NULL
    attr(d, "fixed_coefficients") <- attr(tables[[k]], "fixed_coefficients")
    tables[[k]] <- d
  }
  list(
    tables = tables,
    shared = setdiff(common, both),
    both = both,
    slopes = slopes,
    names = names,
    model = model
  )
}

#' The names of the random slopes (`rv("s")*x`) of a two-level model
#' @keywords internal
#' @noRd
path_random_slopes <- function(tables, call) {
  named <- lapply(tables, \(d) unique(d$rv[path_is_random(d)]))
  if (length(named$between) > 0) {
    cli::cli_abort(
      "Random slopes ({.code rv()}) must be in the within level, not in the between level: {.val {named$between}}.",
      call = call
    )
  }
  taken <- intersect(named$within, path_variables(tables$within[tables$within$op != "~1", , drop = FALSE]))
  if (length(taken) > 0) {
    cli::cli_abort(
      "The name of a random slope cannot be that of a variable in the within level: {.val {taken}}.",
      call = call
    )
  }
  as.character(named$within)
}

#' Which rows of a parameter table are paths with random slopes
#' @keywords internal
#' @noRd
path_is_random <- function(d) {
  rv <- d$rv %||% rep(NA_character_, nrow(d))
  !is.na(rv) & nzchar(rv) & d$lhs != rv
}

#' Tables in which each random slope is a variable of the between level, with
#' its mean, and has no value in the within level
#' @keywords internal
#' @noRd
path_slope_tables <- function(tables, slopes) {
  if (length(slopes) == 0) {
    return(tables)
  }
  w <- tables$within
  # (lavaan has 0 for the paths, fixed)
  random <- path_is_random(w)
  for (col in intersect(c("est", "ustart", "free", "se", "z", "pvalue", "ci.lower", "ci.upper"), names(w))) {
    w[[col]][random] <- NA
  }
  tables$within <- w

  b <- tables$between
  fixed <- attr(b, "fixed_coefficients")
  # lavaan defines each as a latent variable (`s =~ s`)
  b <- b[!(b$op == "=~" & b$lhs == b$rhs & b$lhs %in% slopes), , drop = FALSE]
  # one with no parameter written has a variance
  used <- path_variables(b[b$op %in% c(path_directed_ops, "~~"), , drop = FALSE])
  add <- \(v, op, rhs) data.frame(lhs = v, op = rep(op, length(v)), rhs = rhs, user = rep(1L, length(v)))
  new <- setdiff(slopes, used)
  b <- dplyr::bind_rows(b, add(new, "~~", new))
  # its mean is the average effect, which the path does not show
  new <- setdiff(slopes, b$lhs[b$op == "~1"])
  b <- dplyr::bind_rows(b, add(new, "~1", rep("", length(new))))
  b$user[b$op == "~1" & b$lhs %in% slopes] <- 1L
  b$rv <- NULL
  attr(b, "fixed_coefficients") <- fixed
  tables$between <- b
  tables
}

#' The levels of lavaan syntax, each read as a model of its own, so that
#' coefficients are completed at each level
#' @keywords internal
#' @noRd
path_level_syntax <- function(model, call) {
  lines <- unlist(strsplit(paste(model, collapse = "\n"), "\n", fixed = TRUE))
  starts <- grep("^\\s*level\\s*:", lines, ignore.case = TRUE)
  if (length(starts) < 2) {
    return(NULL)
  }
  if (any(grepl("^\\s*group\\s*:", lines, ignore.case = TRUE))) {
    path_abort_level_groups(call)
  }
  # (the variances implied by a model with random slopes are not constant)
  complete <- !any(grepl("^[^#]*\\brv\\(", lines))
  names <- gsub("^\\s*level\\s*:\\s*|[\"']|\\s*(#.*)?$", "", lines[starts], ignore.case = TRUE)
  ends <- c(starts[-1] - 1, length(lines))
  tables <- Map(\(a, b) {
    path_syntax_partable(lines[seq_len(b - a) + a], complete = complete, call = call)
  }, starts, ends)
  stats::setNames(tables, names)
}

#' The levels of a fitted model, or of a parameter table
#' @keywords internal
#' @noRd
path_level_fit <- function(model, call) {
  is_fit <- inherits(model, "lavaan")
  if (is_fit && lavaan::lavInspect(model, "nlevels") < 2) {
    return(NULL)
  }
  if (!is_fit && is.data.frame(model) && all(c("lhs", "op", "rhs") %in% names(model)) &&
    !any(c("level", "block", "group") %in% names(model))) {
    # as from lavaan::standardizedSolution()
    main <- model[model$op %in% c(path_directed_ops, "~~"), c("lhs", "op", "rhs")]
    if (anyDuplicated(as.data.frame(main)) > 0) {
      cli::cli_abort(
        c(
          "{.arg model} has more than one row for the same parameter.",
          i = "If the model has levels or groups, the table needs a column {.field level} or {.field group}. It is easier to give the fitted model."
        ),
        call = call
      )
    }
  }
  if (!is_fit && !(is.data.frame(model) && "level" %in% names(model))) {
    return(NULL)
  }
  full <- if (is_fit) as.data.frame(lavaan::parTable(model)) else as.data.frame(model)
  # (lavaan has no standardized estimates for models with random slopes)
  random <- is_fit && any(path_is_random(full))
  pt <- if (random) {
    as.data.frame(lavaan::parameterEstimates(model))
  } else {
    as.data.frame(as_partable(model, arg = "model", call = call)) |>
      path_std_intervals(model)
  }
  if (!all(c("lhs", "op", "rhs", "level") %in% names(pt))) {
    return(NULL)
  }
  pt <- pt[pt$op %in% c(path_directed_ops, "~~", "~1"), , drop = FALSE]
  levels <- setdiff(unique(pt$level), c(0, "", NA))
  if (length(levels) < 2) {
    return(NULL)
  }
  if ("group" %in% names(pt) && length(setdiff(unique(pt$group), c(0, "", NA))) > 1) {
    path_abort_level_groups(call)
  }
  if (is_fit) {
    key <- \(d) paste(d$lhs, d$op, d$rhs, d$level)
    for (col in setdiff(c("user", "free", if (random) "rv"), names(pt))) {
      pt[[col]] <- full[[col]][match(key(pt), key(full))]
    }
  }
  # lavaan's own labels (`.p2.`) are not names to show
  if ("label" %in% names(pt)) {
    pt$label[is.na(pt$label) | grepl("^\\.p[0-9]+\\.$", pt$label)] <- ""
  }
  stats::setNames(lapply(levels, \(l) pt[pt$level %in% l, , drop = FALSE]), levels)
}

#' Whether a diagram is of a two-level model with random slopes
#' @keywords internal
#' @noRd
path_has_slopes <- function(x) {
  any(path_is_random(x@data))
}

path_abort_slopes <- function(message, call) {
  cli::cli_abort(
    c(
      message,
      i = "lavaan has no standardized estimates for models with random slopes, because the variance of the outcome depends on the predictor."
    ),
    call = call
  )
}

path_abort_level_groups <- function(call) {
  cli::cli_abort(
    c(
      "Path diagrams of two-level models with several groups are not supported yet.",
      i = "Fit or draw one group at a time."
    ),
    call = call
  )
}

#' The diagram of a two-level model
#' @param shared from path_level_tables()
#' @param args the arguments given to ob_path_diagram(), except `model` and
#'   `scores`
#' @param scores whether to draw the scores between the levels (`NULL` for
#'   where there is room for them)
#' @keywords internal
#' @noRd
path_level_diagram <- function(shared, args, scores = NULL, call = rlang::caller_env()) {
  unused <- c(
    direction = !is.null(args$direction),
    waves = !(is.null(args$waves) || isFALSE(args$waves)),
    columns = isTRUE(args$columns)
  )
  if (any(unused)) {
    bad <- names(unused)[unused]
    cli::cli_abort("{.arg {bad}} cannot be used with a two-level model.", call = call)
  }
  if (!is.null(scores) && !rlang::is_bool(scores)) {
    cli::cli_abort(
      "{.arg scores} must be {.code NULL}, {.code TRUE}, or {.code FALSE}, not {.obj_type_friendly {scores}}.",
      call = call
    )
  }
  labels <- path_level_labels(shared, args$labels, call = call)
  levels <- names(shared$tables)
  if (length(shared$slopes) > 0) {
    random <- path_is_random(shared$tables$within)
    shared$tables$within$slope_label <- ifelse(random, labels$nodes[shared$tables$within$rv], "")
    if (inherits(shared$model, "lavaan")) {
      args$estimates <- args$estimates %||% "est"
      if (args$estimates %in% c("std.all", "std.lv")) {
        path_abort_slopes("{.arg model} has no standardized estimates.", call = call)
      }
    }
  }
  kind <- vapply(levels, \(k) path_level_kind(shared, k), character(1))
  in_order <- all(kind != "layers")
  if (is.null(scores)) {
    scores <- in_order
  } else if (scores && !in_order) {
    cli::cli_abort(
      c(
        "There is no room for the scores of the variables between the levels.",
        i = "They can be drawn if the variables with parts at both levels are only indicators, or if no two of them are side by side in a layer.",
        i = "With {.code scores = FALSE}, each level is drawn without them."
      ),
      call = call
    )
  }
  scores <- scores && length(shared$shared) > 0

  color_by <- args$color_by
  args$color_by <- "none"
  residuals <- path_residual_style(args$residuals %||% diagram_option("residuals"), call = call)@draw
  once <- path_warn_once()
  line_up <- scores || (length(shared$shared) > 0 && all(kind == "indicators"))
  # connectors are drawn once, after the levels are joined (path_rebuild()),
  # unless how much room they take decides where the levels go
  if (scores && is.null(path_defer$ids)) {
    path_defer$ids <- character(0)
    on.exit(path_defer$ids <- NULL, add = TRUE)
    settle <- \() path_defer$ids <- NULL
  } else {
    settle <- \() NULL
  }
  made <- lapply(stats::setNames(levels, levels), \(k) {
    mine <- args
    # (levels are lined up by the places of their variables across the page)
    mine$columns <- FALSE
    mine$labels <- labels$nodes[names(labels$nodes) %in% path_variables(shared$tables[[k]])]
    if (kind[[k]] == "indicators") {
      # the indicators of both levels are on the side of the scores
      mine$direction <- if (k == "between") "up" else "down"
      if (scores && is.null(args$node_sep) && is.null(args$node_spacing)) {
        mine$node_sep <- path_score_node_sep[[if (residuals == "arrow") "error" else residuals]]
      }
    } else if (scores) {
      mine$direction <- "right"
    }
    once(do.call("ob_path_diagram", c(list(model = shared$tables[[k]]), mine), quote = TRUE))
  })

  # one place across for the two parts of each variable: that of the level in
  # which their order means the most
  first <- if (kind[["within"]] == "chain") {
    "within"
  } else if (kind[["between"]] == "chain") {
    "between"
  } else {
    levels[which.max(vapply(shared$tables, \(d) length(unique(d$lhs[d$op %in% path_indicator_ops])), numeric(1)))]
  }
  if (line_up) {
    made <- path_level_line_up(made, shared, first, rows = scores & kind != "indicators", residuals = if (residuals == "arrow") "error" else residuals)
  } else {
    middle <- \(d) mean(range(d@layout$x))
    made$between <- nudge(made$between, x = middle(made$within) - middle(made$between), y = 0)
  }
  settle()
  x <- path_join_levels(made, shared, scores, args, labels, kind)
  if (is.null(color_by)) path_color_by(x, NULL, call = call) else path_color_by(x, color_by, call = call)
}

#' How the variables with parts at both levels are related within a level
#' @returns `"indicators"` if they are only indicators of latent variables,
#'   `"chain"` if they have paths and no two share a layer, `"row"` if they have
#'   only covariances, and `"layers"` if they do not fit in a row
#' @keywords internal
#' @noRd
path_level_kind <- function(shared, k) {
  d <- shared$tables[[k]]
  v <- paste0(shared$shared, path_level_suffix[[k]], recycle0 = TRUE)
  loads <- d$rhs[d$op %in% path_indicator_ops]
  directed <- d[d$op == "~", , drop = FALSE]
  has_path <- any(c(directed$lhs, directed$rhs) %in% v)
  if (length(v) == 0 || (all(v %in% loads) && !has_path)) {
    return("indicators")
  }
  if (length(loads) > 0) {
    return("layers")
  }
  if (!has_path) {
    return("row")
  }
  vars <- path_variables(d)
  rank <- node_ranks(vars, data.frame(from = directed$rhs, to = directed$lhs))
  if (anyDuplicated(rank[match(v, vars)])) "layers" else "chain"
}

#' Labels for the nodes, with a subscript for each part
#' @returns a list: `nodes`, by the names of the nodes, and `names` of the
#'   levels
#' @keywords internal
#' @noRd
path_level_labels <- function(shared, labels, call) {
  common <- c(shared$shared, shared$both)
  parts <- as.vector(outer(common, path_level_suffix, paste0))
  own <- setdiff(unlist(lapply(shared$tables, path_variables)), parts)
  names <- shared$names
  given <- path_node_labels(labels, c(common, own), call = call)
  hit <- intersect(names(names), names(given))
  names[hit] <- given[hit]
  text <- stats::setNames(c(common, own), c(common, own))
  hit <- intersect(names(text), names(given))
  text[hit] <- given[hit]
  nodes <- c(text, unlist(lapply(unname(path_level_suffix), \(s) {
    stats::setNames(
      paste0(text[common], "<sub>", substring(s, 2), "</sub>", recycle0 = TRUE),
      paste0(common, s, recycle0 = TRUE)
    )
  })))
  hit <- intersect(names(nodes), names(given))
  nodes[hit] <- given[hit]
  list(nodes = nodes, names = names)
}

#' Give the parts of each variable the same place across at both levels
#' @param made the diagrams of the levels
#' @param first the level whose places are kept
#' @param rows for each level, whether its parts go in a row, with the other
#'   variables of the level beyond them. Random slopes are in the row of the
#'   between level, after the parts.
#' @keywords internal
#' @noRd
path_level_line_up <- function(made, shared, first, rows, residuals = "variance") {
  part <- \(k) paste0(shared$shared, path_level_suffix[[k]])
  at <- \(d, v, col) d@layout[[col]][match(v, d@layout$id)]
  x_of <- at(made[[first]], part(first), "x")
  # (parts in a layer of their own can still be side by side)
  if (length(x_of) > 1) {
    half <- 2 * path_observed_half + 0.5
    order <- order(x_of)
    x_of[order] <- path_spread(x_of[order], half)
  }
  Map(\(d, k, row) {
    lay <- d@layout
    out <- if (k == "between") 1 else -1
    v <- part(k)
    if (row && k == "between" && length(shared$slopes) > 0) {
      x_of <- c(x_of, max(x_of) + seq_along(shared$slopes) * (2 * path_observed_half + path_slope_sep[[residuals]]))
      v <- c(v, shared$slopes)
    }
    x <- lay$x
    y <- lay$y
    i <- match(v, lay$id)
    pt <- d@data
    if (row) {
      x[i] <- x_of
      y[i] <- 0
      others <- setdiff(seq_along(x), i)
      # beyond the parts that each is related to, and beyond the arcs
      # between those
      skips <- path_level_skips(d, stats::setNames(x_of, v))
      reach <- max(0, skips$rise)
      if (k == "within" && length(shared$slopes) > 0) {
        reach <- reach + path_slope_room
      }
      for (j in others) {
        near <- c(
          pt$lhs[pt$op == "~" & pt$rhs == lay$id[j]],
          pt$rhs[pt$op == "~" & pt$lhs == lay$id[j]]
        )
        near <- match(near, v)
        x[j] <- if (all(is.na(near))) mean(x_of) else mean(x_of[near], na.rm = TRUE)
        y[j] <- out * (2 * path_observed_half + path_level_row_sep + reach)
      }
      if (length(others) > 1) {
        order <- others[order(x[others])]
        ids <- lay$id[others]
        covary <- any(pt$op == "~~" & pt$lhs != pt$rhs & pt$lhs %in% ids & pt$rhs %in% ids)
        x[order] <- path_spread(x[order], 2 * path_observed_half + if (covary) path_level_covary_sep else 1)
      }
      for (id in names(skips$rise)) {
        r <- d@recipes[[id]]
        ahead <- diff(x[match(r$vars, lay$id)]) > 0
        d@recipes[[id]]$settings$arc_bend <- path_level_bend * if (ahead) -out else out
        # its label is clear of the arrows that cross it on the way to the row
        if (any(abs(x[others] - skips$middle[[id]]) < path_observed_half)) {
          d@recipes[[id]]$label_settings$position <- 0.3
        }
      }
    } else {
      shift <- x_of - x[i]
      x[i] <- x_of
      ld <- pt[pt$op %in% path_indicator_ops, , drop = FALSE]
      # indicators that the other level does not have stay beside the others
      free <- setdiff(match(unique(ld$rhs), lay$id), c(i, match(unique(ld$lhs), lay$id)))
      x[free] <- x[free] + mean(shift)
      if (length(free) > 0) {
        all <- c(i, free)
        order <- all[order(x[all])]
        apart <- min(diff(sort(lay$x[all])))
        spread <- path_spread(x[order], apart)
        # (only the ones that are free can move)
        x[order] <- ifelse(order %in% free, spread, x[order])
      }
      for (f in unique(ld$lhs)) {
        x[match(f, lay$id)] <- mean(x[match(ld$rhs[ld$lhs == f], lay$id)])
      }
      above <- setdiff(seq_along(x), c(i, free, match(unique(ld$lhs), lay$id)))
      x[above] <- x[above] + mean(shift)
      for (l in unique(lay$y[-c(i, free)])) {
        same <- setdiff(which(lay$y == l), c(i, free))
        if (length(same) > 1) {
          order <- same[order(x[same])]
          x[order] <- path_spread(x[order], min(diff(sort(lay$x[same]))))
        }
      }
    }
    if (!row && k == "between") {
      # what predicts both a random slope and a factor goes above them, or
      # its path to one would go around the other
      slopes <- which(lay$id %in% shared$slopes)
      for (l in unique(y[slopes])) {
        same <- which(y == l)
        j <- same[!(lay$id[same] %in% pt$lhs[pt$op %in% path_directed_ops])]
        j <- j[vapply(lay$id[j], \(v) length(unique(pt$lhs[pt$op == "~" & pt$rhs == v])) > 1, logical(1))]
        if (length(j) > 0) {
          x[j] <- vapply(lay$id[j], \(v) mean(x[match(unique(pt$lhs[pt$op == "~" & pt$rhs == v]), lay$id)]), numeric(1))
          x[j] <- path_spread(x[j], 2 * path_observed_half + path_level_covary_sep)
          y[j] <- y[j] + path_observed_half + path_latent_half + path_level_row_sep
        }
      }
    }
    d <- nudge(d, x = x - lay$x, y = y - lay$y)
    if (row) {
      # those beyond the parts share a layer, which their covariances go around
      beyond <- !(lay$id %in% v)
      d@layout$rank[beyond] <- max(0L, d@layout$rank[!beyond], na.rm = TRUE) + 1L
      d@layout$order[beyond] <- rank(x[beyond], ties.method = "first")
    }
    d
  }, made, names(made), rows)
}

#' The paths of a row that skip some of its variables
#' @param at where the variables are, by name
#' @returns a list: `rise`, how high above the row each arc goes, and
#'   `middle`, where its label is across, by id
#' @keywords internal
#' @noRd
path_level_skips <- function(d, at) {
  rise <- vapply(d@recipes, \(r) {
    if (r$role != "regression" || !all(r$vars %in% names(at))) {
      return(NA_real_)
    }
    ends <- range(at[r$vars])
    if (!any(at > ends[1] & at < ends[2])) {
      return(NA_real_)
    }
    diff(ends) * path_level_bend / 2
  }, numeric(1))
  rise <- rise[!is.na(rise)]
  list(
    rise = rise,
    middle = vapply(d@recipes[names(rise)], \(r) mean(at[r$vars]), numeric(1))
  )
}

#' Join the diagrams of two levels
#' @keywords internal
#' @noRd
path_join_levels <- function(made, shared, scores, args, labels, kind) {
  # the parts of a variable are not observed, so they are drawn as latent
  # variables are, in the size of the observed ones
  made <- Map(\(d, k) {
    v <- c(
      paste0(shared$shared, path_level_suffix[[k]], recycle0 = TRUE),
      # (nor are random slopes observed)
      if (k == "between") intersect(shared$slopes, d@observed@id)
    )
    if (length(v) == 0) {
      return(d)
    }
    was <- d@observed[v]
    half <- min(was@bounding_box@width, was@bounding_box@height) / 2
    maker <- args$latent %||% ob_latent
    new <- maker(center = was@center, label = was@label@label, id = v)
    if (S7::S7_inherits(new, ob_circle)) {
      new@radius <- min(half, path_observed_half)
    }
    list(diagram = d, parts = new, keep = setdiff(d@observed@id, v))
  }, made, names(made))
  plain <- lapply(made, \(m) if (is.list(m)) m$diagram else m)

  # up from the scores, or from the other level
  lay <- lapply(plain, \(d) d@layout)
  if (scores) {
    offset <- vapply(names(plain), \(k) {
      v <- paste0(shared$shared, path_level_suffix[[k]])
      y <- lay[[k]]$y[lay[[k]]$id %in% v]
      away <- 2 * path_observed_half + path_score_sep +
        # (intercepts are on the side of the scores)
        if (path_has_intercepts(plain[[k]], c(v, shared$slopes))) 1 else 0
      if (k == "between") away - min(y) else -away - max(y)
    }, numeric(1))
  } else {
    top <- path_level_extent(plain$within)[["top"]]
    bottom <- path_level_extent(plain$between)[["bottom"]]
    offset <- c(within = 0, between = top - bottom + 3 * path_band_room)
  }
  move <- \(o, k) if (is.null(o)) NULL else nudge(o, x = 0, y = offset[[k]])
  nodes <- function(part) {
    all <- unlist(lapply(names(made), \(k) {
      m <- made[[k]]
      o <- S7::prop(plain[[k]], part)
      if (part == "observed" && is.list(m)) {
        o <- if (length(m$keep) > 0) o[m$keep]
      }
      extra <- if (part == "latent" && is.list(m)) m$parts
      lapply(Filter(Negate(is.null), list(o, extra)), move, k = k)
    }), recursive = FALSE)
    if (length(all) > 0) all
  }
  observed <- nodes("observed")
  x_of <- lay$within$x[match(paste0(shared$shared, "_W", recycle0 = TRUE), lay$within$id)]
  if (scores) {
    maker <- args$observed %||% ob_observed
    observed <- c(observed, list(maker(
      center = ob_point(x_of, 0 * x_of),
      label = path_wrap_names(
        labels$nodes[shared$shared],
        rep(2 * path_observed_half, length(x_of)),
        max(vapply(lay, path_em, numeric(1)))
      ),
      id = shared$shared
    )))
  }

  x <- plain$within
  ids <- lapply(lay, \(l) l$id)
  lay <- Map(\(l, k) {
    l$y <- l$y + offset[[k]]
    v <- paste0(shared$shared, path_level_suffix[[k]], recycle0 = TRUE)
    l$type[l$id %in% c(v, if (k == "between") shared$slopes)] <- "latent"
    l
  }, lay, names(lay))
  score_rows <- if (scores) {
    tibble::tibble(
      id = shared$shared, type = "observed", rank = NA_integer_, order = NA_integer_,
      x = x_of, y = 0
    )
  }
  recipes <- unlist(lapply(unname(plain), \(d) d@recipes), recursive = FALSE)
  if (scores) {
    for (v in as.vector(t(outer(shared$shared, path_level_suffix, paste0)))) {
      to <- substr(v, 1, nchar(v) - 2)
      id <- paste(v, "->", to)
      recipes[[id]] <- list(
        maker = "path", role = "part", vars = c(v, to),
        args = list(label = character(0), id = id, resect = 1),
        settings = list(color = "gray50"), straight = TRUE
      )
    }
  }
  # a path with a random slope has its name, and a dot
  random <- shared$tables$within[path_is_random(shared$tables$within), ]
  for (id in paste(random$lhs, random$op, random$rhs, recycle0 = TRUE)) {
    recipes[[id]]$settings$mark <- mark_dot(position = path_slope_at[["dot"]])
    recipes[[id]]$label_settings$position <- path_slope_at[["name"]]
  }
  join <- \(prop) do.call(c, lapply(unname(plain), S7::prop, prop))
  data <- dplyr::bind_rows(lapply(names(plain), \(k) {
    d <- plain[[k]]@data
    attr(d, "intercepts") <- NULL
    dplyr::mutate(d, level = k)
  }))
  attr(data, "intercepts") <- dplyr::bind_rows(lapply(unname(plain), \(d) attr(d@data, "intercepts")))
  attr(data, "fixed_coefficients") <- attr(plain$within@data, "fixed_coefficients")

  # Everything that is attached to the nodes is drawn again, once they are all
  # in place.
  outward <- join("outward")
  if (scores) {
    for (k in names(plain)) {
      v <- paste0(shared$shared, path_level_suffix[[k]])
      # clear of the arrows to the scores and to other variables
      outward[v] <- if (kind[[k]] == "indicators") 0 else if (k == "between") 315 else 45
      if (k == "between") {
        # (error nodes that covary are all below the row)
        outward[shared$slopes] <- if (is.null(plain[[k]]@errors) || kind[[k]] == "indicators") 0 else 315
      }
      if (kind[[k]] == "indicators") {
        up <- unique(plain[[k]]@data$lhs[plain[[k]]@data$op %in% path_indicator_ops])
        outward[up] <- lapply(up, \(f) {
          on_top <- plain[[k]]@data
          if (any(on_top$op == "~" & on_top$lhs == f & !(on_top$rhs %in% up))) 0 else outward[[f]]
        })
      }
    }
  }
  errors <- nodes("errors")
  bind_nodes <- \(o) if (!is.null(o)) bind_or_null(unlist(lapply(o, unbind), recursive = FALSE))
  x <- S7::set_props(
    x,
    layout = x@layout[0, ],
    observed = NULL, latent = NULL, composites = NULL, errors = NULL, error_labels = NULL,
    intercepts = NULL, paths = NULL, variances = NULL, covariances = NULL,
    corner_labels = NULL
  )
  x@recipes <- recipes
  x@observed <- bind_nodes(observed)
  x@latent <- bind_nodes(nodes("latent"))
  x@composites <- bind_nodes(nodes("composites"))
  x@intercepts <- bind_nodes(nodes("intercepts"))
  x@layout <- rbind(lay$within, score_rows, lay$between)
  x@data <- data
  for (p in c("outward", "error_text", "error_sep", "error_spacing", "error_where", "corner_text", "alignments")) {
    S7::prop(x, p) <- if (p == "outward") outward else join(p)
  }
  x@direction <- plain$within@direction
  x@levels <- lapply(stats::setNames(names(plain), names(plain)), \(k) {
    list(
      ids = ids[[k]],
      parts = c(
        paste0(shared$shared, path_level_suffix[[k]], recycle0 = TRUE),
        if (k == "between") shared$slopes
      ),
      slopes = if (k == "between") shared$slopes,
      direction = plain[[k]]@direction,
      # where the other level is, from the middle of this one
      inner = if (scores) if (k == "between") -1 else 1
    )
  })
  x@effects <- path_defined_effects(shared$model, data, path_estimate_kind(data, args$estimates))
  x@errors <- bind_nodes(errors)
  if (!is.null(x@errors)) {
    for (e in x@errors@id) {
      x@errors[e] <- path_place_error(x, substring(e, 3))
    }
    x@error_labels <- path_error_labels(x)
  }
  x <- path_rebuild(x, names(recipes))
  x@bands <- ob_rectangle(
    center = ob_point(c(0, 0), c(1, -1)),
    width = 1,
    height = 1,
    # (on a white page, "#FFF2E8" and "#DEEFEC")
    fill = vapply(path_level_colors, page_tint, character(1), share = 0.2, USE.NAMES = FALSE),
    color = NA,
    label = ob_label(
      unname(labels$names[c("between", "within")]),
      hjust = 0,
      vjust = c(1, 0),
      fill = NA
    ),
    id = c("between", "within")
  )
  x
}

#' A diagram with only the level that some of its variables are in, for the
#' geometry of what connects them
#' @param vars the variables; if they are in different levels (e.g., a part and
#'   its scores), the diagram is returned as it is
#' @keywords internal
#' @noRd
path_level_view <- function(x, vars) {
  for (l in x@levels) {
    if (all(vars %in% l$ids)) {
      key <- paste0(" level ", l$ids[1])
      kept <- path_node_cache$nodes[[key]]
      if (!is.null(kept)) {
        return(kept)
      }
      recipes <- x@recipes
      lay <- x@layout[x@layout$id %in% l$ids, ]
      # connectors meet a part as they would the variable itself
      lay$type[lay$id %in% l$parts] <- "part"
      if (!is.null(l$inner)) {
        attr(lay, "middle") <- c(mean(lay$x), if (l$inner < 0) min(lay$y) - 1 else max(lay$y) + 1)
      }
      x@layout <- lay
      x@direction <- l$direction
      x@levels <- list()
      x@recipes <- recipes[vapply(recipes, \(r) all(r$vars %in% l$ids), logical(1))]
      if (!is.null(path_node_cache$nodes)) {
        path_node_cache$nodes[[key]] <- x
      }
      return(x)
    }
  }
  x
}

#' Whether any of variables `v` have an intercept that is drawn
#' @keywords internal
#' @noRd
path_has_intercepts <- function(x, v) {
  any(vapply(x@recipes, \(r) r$role == "intercept" && r$vars %in% v, logical(1)))
}

#' Where the intercept of a part of a score goes: clear of the arrow to the
#' score and of the paths in its row
#' @param side of its residual, in degrees
#' @returns degrees, or `NULL` for other variables
#' @keywords internal
#' @noRd
path_part_intercept_side <- function(x, v, side) {
  for (l in x@levels) {
    if (v %in% l$parts && !is.null(l$inner)) {
      beside <- near_equal(sin(side * pi / 180), 0)
      if (v %in% l$slopes && !beside) {
        return(0)
      }
      return((if (beside) l$inner * 45 else 180 - side) %% 360)
    }
  }
  NULL
}

#' The space that a diagram, or one of its levels, takes up
#' @param ids of the variables (`NULL` for all)
#' @returns `left`, `right`, `bottom`, and `top`
#' @keywords internal
#' @noRd
path_level_extent <- function(x, ids = NULL) {
  ids <- ids %||% x@layout$id
  em <- path_em(x@layout)
  boxes <- list()
  add <- \(x, y, half_width = 0, half_height = 0) {
    boxes[[length(boxes) + 1]] <<- c(
      min(x - half_width), max(x + half_width), min(y - half_height), max(y + half_height)
    )
  }
  nodes <- list(x@observed, x@latent, x@composites, x@errors, x@intercepts)
  mine <- c(ids, paste0("e_", ids), paste0("1_", ids))
  for (o in unlist(lapply(nodes, part_objects), recursive = FALSE)) {
    if (o@id %in% mine) {
      box <- o@bounding_box
      add(box@center@x, box@center@y, box@width / 2, box@height / 2)
    }
  }
  recipes <- x@recipes
  for (part in c("paths", "variances", "covariances")) {
    for (l in path_label_lines(S7::prop(x, part), em)) {
      if (all(recipes[[l$id]]$vars %in% ids)) {
        add(l$points[, 1], l$points[, 2])
        if (!anyNA(c(l$center, l$size))) {
          add(l$center[1], l$center[2], l$size[1] / 2, l$size[2] / 2)
        }
      }
    }
  }
  for (o in list(x@error_labels, x@corner_labels)) {
    k <- if (!is.null(o)) which(sub("^e_", "", o@id) %in% ids)
    if (length(k) > 0) {
      add(o@center@x[k], o@center@y[k], 1.5 * em, 0.7 * em)
    }
  }
  boxes <- do.call(rbind, boxes)
  c(left = min(boxes[, 1]), right = max(boxes[, 2]), bottom = min(boxes[, 3]), top = max(boxes[, 4]))
}

#' The bands behind the levels, around what is in each of them now
#' @param bands as they were set, for their styles
#' @keywords internal
#' @noRd
path_level_bands <- function(x, bands) {
  if (is.null(bands) || length(x@levels) == 0) {
    return(bands)
  }
  k <- match(bands@id, names(x@levels))
  if (anyNA(k)) {
    return(bands)
  }
  e <- do.call(rbind, lapply(x@levels[k], \(l) path_level_extent(x, l$ids)))
  room <- path_band_room
  named <- 1.3 * path_em(x@layout)
  outer <- bands@id == "between"
  top <- e[, "top"] + room + ifelse(outer, named, 0)
  bottom <- e[, "bottom"] - room - ifelse(outer, 0, named)
  left <- min(e[, "left"]) - room
  right <- max(e[, "right"]) + room
  bands@center <- ob_point(rep((left + right) / 2, length(k)), unname(top + bottom) / 2)
  bands@width <- rep(right - left, length(k))
  bands@height <- unname(top - bottom)
  if (S7::S7_inherits(bands@label, ob_label)) {
    # in the outer corner on the left
    bands@label@center <- ob_point(
      rep(left + 0.3 * room, length(k)),
      unname(ifelse(outer, top - 0.3 * room, bottom + 0.3 * room))
    )
  }
  bands
}
