# Path diagrams of models with several groups ----
#
# A diagram of a model with several groups has a whole diagram for each group
# in `@groups`. Its own parts are those of the first group, except that they
# have every variable and parameter that any group has: parts are chosen
# from them, and moved variables get their new places from them. What is done
# to them is then done in each group (path_in_groups()).
#
# Every group's diagram is made from a parameter table with the same rows, so
# that all have the same layout, with room for the widest labels. What a
# group lacks is removed from its diagram at the end.

#' The parameter tables of a model with several groups
#' @returns `NULL` for a model with one group; otherwise a list: `tables`
#'   (one for each group, all with the same rows), `present` (which rows each
#'   group has), `names` (of the groups), and the `model`
#' @keywords internal
#' @noRd
path_group_tables <- function(model, call = rlang::caller_env()) {
  is_fit <- inherits(model, "lavaan")
  if (is_fit && lavaan::lavInspect(model, "ngroups") < 2) {
    return(NULL)
  }
  if (!is_fit && !(is.data.frame(model) && "group" %in% names(model))) {
    return(NULL)
  }
  pt <- as.data.frame(as_partable(model, arg = "model", call = call)) |>
    path_std_intervals(model)
  if (!("group" %in% names(pt)) || !all(c("lhs", "op", "rhs") %in% names(pt))) {
    return(NULL)
  }
  full <- if (is_fit) as.data.frame(lavaan::parTable(model)) else pt
  key <- \(d) paste(d$lhs, d$op, d$rhs)
  if (is_fit) {
    k <- match(paste(key(pt), pt$group), paste(key(full), full$group))
    for (col in setdiff(c("user", "free", "plabel"), names(pt))) {
      pt[[col]] <- full[[col]][k]
    }
  }
  drawn <- pt$op %in% c(path_directed_ops, "~~", "~1")
  groups <- setdiff(unique(pt$group[drawn]), c(0, "", NA))
  if (length(groups) < 2) {
    return(NULL)
  }
  if ("level" %in% names(pt) && length(setdiff(unique(pt$level), c(0, NA))) > 1) {
    # path_partable() stops for these
    return(NULL)
  }
  names <- if (is_fit) {
    lavaan::lavInspect(model, "group.label")[as.integer(groups)]
  } else if (is.numeric(groups)) {
    paste("Group", groups)
  } else {
    as.character(groups)
  }
  pt <- pt[drawn & pt$group %in% groups, , drop = FALSE]
  pt <- dplyr::bind_rows(path_same_order(split(pt, factor(pt$group, groups))))
  id <- unique(key(pt))
  across <- path_across_groups(pt, full, id, groups)
  # lavaan's own labels (`.p2.`) are not names to show
  if ("label" %in% names(pt)) {
    pt$label[is.na(pt$label) | grepl("^\\.p[0-9]+\\.$", pt$label)] <- ""
  }
  made <- path_align_tables(pt, groups, across)
  list(tables = made$tables, present = made$present, names = names, model = model)
}

#' A parameter table for each group (or model), all with the same rows
#' @param pt a table with the rows of all the groups
#' @returns a list of `tables`, and of which rows each group has (`present`)
#' @keywords internal
#' @noRd
path_align_tables <- function(pt, groups, across = NULL) {
  key <- \(d) paste(d$lhs, d$op, d$rhs)
  id <- unique(key(pt))
  rows <- lapply(groups, \(g) {
    here <- which(pt$group == g)
    here[match(id, key(pt[here, ]))]
  })
  first <- pt[match(id, key(pt)), ]
  std <- intersect(c("std.all", "est"), names(pt))
  size <- if (length(std) == 0) {
    rep(0, length(id))
  } else {
    rowMeans(do.call(cbind, lapply(rows, \(k) abs(pt[[std[1]]][k]))), na.rm = TRUE)
  }
  user <- if ("user" %in% names(pt)) {
    do.call(pmax, c(lapply(rows, \(k) pt$user[k]), na.rm = TRUE))
  }
  tables <- lapply(seq_along(groups), \(i) {
    d <- pt[rows[[i]], , drop = FALSE]
    d[c("lhs", "op", "rhs")] <- first[c("lhs", "op", "rhs")]
    d$group <- groups[i]
    d$user <- user
    if ("label" %in% names(d)) {
      d$label[is.na(d$label)] <- ""
    }
    d$across <- across
    # which factor an indicator belongs to is the same in every group
    d$loading_size <- size
    rownames(d) <- NULL
    d
  })
  list(tables = tables, present = lapply(rows, \(k) !is.na(k)))
}

#' Whether each parameter is held `"equal"` across the groups, is `"fixed"`
#' to the same value in all of them, or is `"free"` to differ
#'
#' lavaan gives parameters held equal the same label (its own, or one in the
#' syntax), or has a row in its table that says so (e.g., `.p2. == .p25.`, or
#' `a1 == a2`).
#' @keywords internal
#' @noRd
path_across_groups <- function(pt, full, id, groups) {
  tokens <- \(d) lapply(seq_len(nrow(d)), \(i) {
    v <- c(d$label[i], d$plabel[i])
    v[!is.na(v) & nzchar(v)]
  })
  own <- tokens(pt)
  same <- unique(unlist(own))
  root <- stats::setNames(seq_along(same), same)
  join <- function(v) {
    r <- root[intersect(v, names(root))]
    if (length(r) > 1) {
      root[root %in% r] <<- min(r)
    }
  }
  lapply(own, join)
  eq <- full[full$op == "==", , drop = FALSE]
  for (i in seq_len(nrow(eq))) {
    ends <- trimws(c(eq$lhs[i], eq$rhs[i]))
    if (all(ends %in% names(root))) {
      join(ends)
    }
  }
  set <- vapply(own, \(v) if (length(v) > 0) root[[v[1]]] else NA_integer_, 1L)
  key <- paste(pt$lhs, pt$op, pt$rhs)
  vapply(id, \(i) {
    k <- which(key == i)
    if (length(k) < length(groups)) {
      return("free")
    }
    is_fixed <- !is.null(pt$free) && all(pt$free[k] %in% 0)
    if (is_fixed && (is.null(pt$est) || isTRUE(diff(range(pt$est[k])) < 1e-8))) {
      return("fixed")
    }
    if (!anyNA(set[k]) && length(unique(set[k])) == 1) "equal" else "free"
  }, character(1), USE.NAMES = FALSE)
}

#' The diagram of a model with several groups
#' @param shared from path_group_tables()
#' @param args the arguments given to ob_path_diagram(), except `model`
#' @keywords internal
#' @noRd
path_grouped_diagram <- function(shared, args, groups) {
  is_combined <- groups == "combined"
  once <- path_warn_once()
  made <- lapply(shared$tables, \(d) {
    attr(d, "shared") <- list(tables = shared$tables, combined = is_combined)
    once(do.call("ob_path_diagram", c(list(model = d), args), quote = TRUE))
  })
  kind <- path_estimate_kind(shared$tables[[1]], args$estimates)
  effects <- if (is.null(shared$titles)) {
    path_defined_effects(shared$model, shared$tables[[1]], kind, groups = shared$names)
  } else {
    # each model has effects of its own
    each <- lapply(unname(shared$model), path_defined_effects, data = shared$tables[[1]], kind = kind)
    all <- dplyr::bind_rows(each)
    list(all = all[!duplicated(all$name), ], each = each)
  }
  if (is_combined) {
    x <- path_combine(made, shared)
    x@models <- shared$titles %||% character(0)
    # (one list cannot have the effects of several models)
    x@effects <- if (is.null(shared$titles)) effects$all else effects$all[0, ]
    return(x)
  }
  made <- Map(\(d, e) {
    d@effects <- e
    d
  }, made, effects$each)
  x <- made[[1]]
  x@effects <- effects$all
  x@models <- shared$titles %||% character(0)
  x@groups <- stats::setNames(
    lapply(seq_along(made), \(i) path_dash_missing(path_prune(made[[i]], shared$tables[[i]], shared$present[[i]]))),
    shared$names
  )
  x
}

#' Text for the layout to leave room for, one for each parameter: the widest
#' of the groups, or all of them together in a combined diagram
#' @param label a function that gives a table's labels
#' @keywords internal
#' @noRd
path_shared_text <- function(shared, label) {
  text <- do.call(cbind, lapply(shared$tables, label))
  if (shared$combined) {
    return(path_join_text(text))
  }
  width <- matrix(label_size_estimate(c(text))$width, nrow(text))
  text[cbind(seq_len(nrow(text)), max.col(width, ties.method = "first"))]
}

#' The text of several groups (columns) as one label for each row
#' @keywords internal
#' @noRd
path_join_text <- function(text) {
  apply(text, 1, \(v) {
    if (all(!nzchar(v))) {
      return("")
    }
    if (length(unique(v)) == 1) {
      return(v[1])
    }
    # (a dash for a group without the parameter)
    v[!nzchar(v)] <- "\u2013"
    paste(v, collapse = " / ")
  }) |>
    unname()
}

#' The text of a diagram's labels, by the marks that path_relabel() takes
#' @keywords internal
#' @noRd
path_label_text <- function(x) {
  text <- \(lb) {
    if (S7::S7_inherits(lb, ob_label)) lb@label else if (is.character(lb) && length(lb) == 1) lb else ""
  }
  out <- vapply(x@recipes, \(r) text(r$args$label), character(1))
  names(out) <- paste0(path_label_mark, names(x@recipes), recycle0 = TRUE)
  errors <- part_objects(x@errors)
  inside <- vapply(errors, \(e) text(e@label), character(1))
  names(inside) <- paste0(path_label_mark, vapply(errors, \(e) e@id, character(1)), recycle0 = TRUE)
  beside <- x@error_text
  names(beside) <- paste0(path_error_label_mark, "e_", names(beside), recycle0 = TRUE)
  c(out, inside, beside)
}

#' One diagram with the labels of all the groups' diagrams
#' @keywords internal
#' @noRd
path_combine <- function(made, shared) {
  x <- made[[1]]
  text <- do.call(cbind, lapply(made, path_label_text))
  new <- path_join_text(text)
  change <- which(new != text[, 1])
  corners <- do.call(cbind, lapply(made, \(d) d@corner_text))
  if (length(corners) > 0) {
    x@corner_text <- stats::setNames(path_join_text(corners), rownames(corners))
    x@corner_labels <- path_corner_labels(x)
  }
  # the numbers of one group are not those of the diagram
  x@data <- x@data[intersect(names(x@data), c("lhs", "op", "rhs", "label", "user", "across", "loading_size", "differs"))]
  if (!is.null(x@data$differs)) {
    x@data$missing <- FALSE
  }
  if (length(change) > 0) {
    x <- path_relabel(x, rownames(text)[change], new[change])
  }
  x
}

#' Remove the parameters and variables that a group does not have
#' @param table,present the group's table, and which of its rows are its own
#' @keywords internal
#' @noRd
path_prune <- function(x, table, present) {
  if (all(present)) {
    return(x)
  }
  key <- \(d) trimws(paste(d$lhs, d$op, d$rhs))
  gone <- key(table)[!present]
  errors <- names(x@error_text)
  errors <- errors[paste(errors, "~~", errors) %in% gone]
  ids <- intersect(c(gone, paste0("e_", errors, " -> ", errors, recycle0 = TRUE)), names(x@recipes))
  if (length(ids) > 0) {
    x <- path_omit(x, ids)
  }
  ints <- attr(x@data, "intercepts")
  x@data <- x@data[!(key(x@data) %in% gone), , drop = FALSE]
  attr(x@data, "intercepts") <- ints[!(key(ints) %in% gone), , drop = FALSE]
  vars <- unique(c(x@data$lhs, x@data$rhs))
  vars <- setdiff(x@layout$id, union(vars, unlist(strsplit(vars, ":", fixed = TRUE))))
  if (length(vars) > 0) {
    for (part in c("observed", "latent", "composites")) {
      S7::prop(x, part) <- bind_or_null(Filter(\(o) !(o@id %in% vars), part_objects(S7::prop(x, part))))
    }
    x@layout <- x@layout[!(x@layout$id %in% vars), ]
    x@corner_labels <- path_corner_labels(x)
  }
  x
}

# Changing every group ----

# the diagram that parts are chosen from while a group's diagram is changed
# (`base`), and the parameter tables that say which are significant (`tables`)
path_known <- new.env(parent = emptyenv())

#' Do `f` to a diagram, or to the diagrams of its groups
#'
#' With several groups, `f` is also done to the diagram's own parts (see the
#' top of this file). Parts are chosen from those (path_select()), and a
#' part that a group does not have is skipped there. A warning that several
#' groups give is shown once.
#' @param group names of groups, or `NULL` for all
#' @param removes whether `f` removes parts. What is removed from only some
#'   groups stays in the diagram's own parts, where it can be chosen for the
#'   others.
#' @keywords internal
#' @noRd
path_in_groups <- function(x, f, group = NULL, removes = FALSE, call = rlang::caller_env()) {
  groups <- x@groups
  if (!is.null(group)) {
    if (length(groups) == 0) {
      cli::cli_abort("{.arg group} is only for diagrams that have a diagram for each of several groups.", call = call)
    }
    if (!is.character(group) || length(group) == 0 || !all(group %in% names(groups))) {
      cli::cli_abort(
        "{.arg group} must be among the diagram's groups: {.val {names(groups)}}.",
        call = call
      )
    }
  }
  if (length(groups) == 0) {
    return(f(x))
  }
  once <- path_warn_once()
  outer_tables <- path_known$tables
  on.exit(path_known$tables <- outer_tables, add = TRUE)
  run <- \(d, tables = list(d@data)) {
    path_known$tables <- tables
    once(f(d))
  }
  x@groups <- list()
  base <- x
  if (is.null(group) || all(names(groups) %in% group) || (!removes && names(groups)[1] %in% group)) {
    # (a path that is not significant in only some groups is not removed)
    x <- run(x, if (removes) lapply(groups, \(g) g@data) else list(x@data))
  }
  outer <- path_known$base
  path_known$base <- base
  on.exit(path_known$base <- outer, add = TRUE)
  k <- group %||% names(groups)
  groups[k] <- lapply(groups[k], run)
  x@groups <- groups
  if (nrow(x@intervals) > 0 || any(vapply(groups, \(g) nrow(g@intervals) > 0, logical(1)))) {
    x <- path_sync_intervals(x)
  }
  x
}

#' A function that evaluates an expression, leaving out warnings it has shown
#' @keywords internal
#' @noRd
path_warn_once <- function() {
  seen <- character(0)
  function(expr) {
    withCallingHandlers(expr, warning = \(w) {
      if (conditionMessage(w) %in% seen) {
        rlang::cnd_muffle(w)
      }
      seen <<- c(seen, conditionMessage(w))
    })
  }
}

#' Everything that can be chosen in a diagram, as path_select() gives it
#' @keywords internal
#' @noRd
path_present <- function(x) {
  parts <- c(names(x@recipes), unlist(path_node_ids(x), use.names = FALSE))
  c(
    parts,
    paste0(path_label_mark, parts, recycle0 = TRUE),
    paste0(path_error_label_mark, if (!is.null(x@error_labels)) x@error_labels@id, recycle0 = TRUE)
  )
}

#' Settings with one value for each chosen part, for the parts a group has
#' @param chosen from path_select(), with an attribute `all` if the group
#'   does not have some of the parts chosen
#' @keywords internal
#' @noRd
path_present_settings <- function(settings, chosen) {
  all <- attr(chosen, "all")
  if (is.null(all)) {
    return(settings)
  }
  lapply(settings, \(v) {
    if (length(v) == length(all) && length(v) > 1 && (is.atomic(v) || is.list(v))) {
      v[all %in% chosen]
    } else {
      v
    }
  })
}

#' Pass a change made with `@` to the diagram's parts on to its groups
#'
#' Nodes that changed replace those of the groups. Connectors and labels have
#' the numbers of their groups, so only the properties of style that changed
#' are set.
#' @keywords internal
#' @noRd
path_pass_on <- function(x, part, old, value) {
  index <- function(o) {
    o <- part_objects(o)
    stats::setNames(o, vapply(o, \(i) as.character(i@id), character(1)))
  }
  old <- index(old)
  value <- index(value)
  ids <- intersect(names(value), names(old))
  ids <- ids[!vapply(ids, \(i) identical(old[[i]], value[[i]]), logical(1))]
  if (length(ids) == 0) {
    return(x)
  }
  is_node <- part %in% c("observed", "latent", "composites", "intercepts")
  changed <- function(a, b) {
    p <- intersect(style_prop_names, intersect(S7::prop_names(a), S7::prop_names(b)))
    p <- p[!vapply(p, \(i) identical(S7::prop(a, i), S7::prop(b, i)), logical(1))]
    stats::setNames(lapply(p, \(i) S7::prop(b, i)), p)
  }
  x@groups <- lapply(x@groups, \(d) {
    here <- index(S7::prop(d, part))
    for (i in intersect(ids, names(here))) {
      if (is_node) {
        here[[i]] <- value[[i]]
        next
      }
      S7::props(here[[i]]) <- changed(old[[i]], value[[i]])
      labels <- lapply(list(old[[i]], value[[i]], here[[i]]), \(o) {
        if (S7::prop_exists(o, "label")) o@label
      })
      if (all(vapply(labels, S7::S7_inherits, logical(1), class = ob_label))) {
        S7::props(labels[[3]]) <- changed(labels[[1]], labels[[2]])
        here[[i]]@label <- labels[[3]]
      }
    }
    S7::prop(d, part) <- bind_or_null(unname(here))
    d
  })
  x
}

# Drawing ----

#' Add the diagrams of the groups to a plot, each in a facet of its own
#' @keywords internal
#' @noRd
path_add_groups <- function(object, plot) {
  before <- plot$layers
  groups <- names(object@groups)
  # (the names of models can have fit measures below them)
  titles <- if (length(object@models) > 0) unname(object@models[groups]) else groups
  layers <- list()
  for (g in groups) {
    plot$layers <- list()
    plot <- plot + object@groups[[g]]
    layers <- c(layers, lapply(plot$layers, \(l) {
      if (is.data.frame(l$data) && nrow(l$data) > 0) {
        l$data$.group <- factor(rep(titles[match(g, groups)], nrow(l$data)), titles)
      }
      l
    }))
  }
  plot$layers <- c(before, layers)
  if (!inherits(plot$facet, "FacetNull")) {
    return(plot)
  }
  if (is.null(plot$theme$panel.spacing)) {
    # room between the facets for labels that stick out of them
    size <- ggplot2::calc_element("text", plot$theme)$size %||% 11
    plot <- plot + ggplot2::theme(panel.spacing = grid::unit(2.5 * size, "pt"))
  }
  plot + ggplot2::facet_wrap(~.group, nrow = path_group_rows(length(groups), layers))
}

#' The number of rows of facets that draws the diagrams largest, in a figure
#' of 7 by 5 inches, less the room between facets and for their titles
#' @param layers the layers of the diagrams, whose data say how wide and
#'   tall they are
#' @keywords internal
#' @noRd
path_group_rows <- function(n, layers) {
  extent <- function(axis) {
    v <- unlist(lapply(layers, \(l) {
      d <- l$data
      if (!is.data.frame(d)) {
        return(NULL)
      }
      keep <- names(d) %in% c(axis, paste0(axis, c("end", "min", "max")))
      unlist(Filter(is.numeric, as.list(d)[keep]), use.names = FALSE)
    }))
    diff(range(v, finite = TRUE))
  }
  rows <- seq_len(n)
  columns <- ceiling(n / rows)
  size <- pmin(
    (7 - 0.4 * columns) / columns / extent("x"),
    (5 - 0.7 * rows) / rows / extent("y")
  )
  rows[which.max(round(size, 6))]
}
