# Prototype: path diagrams of models with several groups (2026-12-24).
#
#   g <- group_diagrams(fit)                   # one diagram for each group
#   plot_groups(g)                             # as facets
#   plot_groups(restyle_groups(g, "free", color = "firebrick"))
#   combined_diagram(fit)                      # one diagram, ".45 / .62"
#
# Run from the package folder, after devtools::load_all().

#' The parameters of a model with several groups: one row for each parameter,
#' with its text in each group, and its status
#'
#' `status` is "equal" (held equal across groups), "fixed" (the same fixed
#' value in every group), or "free".
group_table <- function(fit, estimates = "std.all", signif = FALSE) {
  pt <- as.data.frame(as_partable(fit))
  full <- as.data.frame(lavaan::parTable(fit))
  key <- \(d) paste(d$lhs, d$op, d$rhs)
  k <- match(paste(key(pt), pt$group), paste(key(full), full$group))
  pt$free <- full$free[k]
  pt$user <- full$user[k]
  pt <- pt[pt$op %in% c("=~", "~", "~~"), ]
  # lavaan's own labels (.p2.) join parameters held equal, but are not names
  if (is.null(pt$label)) pt$label <- ""
  shared <- pt$label
  pt$label[grepl("^\\.p[0-9]+\\.$", pt$label)] <- ""
  pt$text <- path_estimate_labels(pt, estimates, signif)
  names <- lavaan::lavInspect(fit, "group.label")
  id <- unique(key(pt))
  text <- vapply(seq_along(names), \(g) {
    d <- pt[pt$group == g, ]
    d$text[match(id, key(d))]
  }, character(length(id)))
  status <- vapply(id, \(i) {
    k <- which(key(pt) == i)
    if (length(k) < length(names)) return("free")
    if (all(pt$free[k] == 0) && diff(range(pt$est[k])) < 1e-8) return("fixed")
    if (all(nzchar(shared[k])) && length(unique(shared[k])) == 1) "equal" else "free"
  }, "")
  size <- vapply(id, \(i) mean(abs(pt$std.all[key(pt) == i]), na.rm = TRUE), 1)
  first <- pt[match(id, key(pt)), ]
  list(
    pt = first, id = id, size = unname(size), status = unname(status),
    text = `colnames<-`(text, names), names = names
  )
}

# The diagram that the groups share, with `text` for its labels. Its layout
# depends on the mean loadings and the given labels, so it is one layout.
group_base <- function(tab, text, ...) {
  pt <- tab$pt[c("lhs", "op", "rhs")]
  pt$std.all <- tab$size
  pt$label <- text
  ob_path_diagram(pt, estimates = "none", ...)
}

group_diagrams <- function(fit, estimates = "std.all", signif = FALSE, ...) {
  tab <- group_table(fit, estimates, signif)
  # room for the widest label of each parameter
  text <- tab$text
  text[is.na(text)] <- ""
  widest <- apply(text, 1, \(x) x[which.max(nchar(x))])
  base <- group_base(tab, widest, ...)
  out <- lapply(tab$names, \(g) {
    k <- match(names(base@recipes), tab$id)
    new <- text[k, g]
    change <- !is.na(k) & new != widest[k]
    d <- base
    if (any(change)) {
      d <- path_relabel(d, paste0(path_label_mark, names(base@recipes)[change]), unname(new[change]))
    }
    # residual variances beside error nodes are not connectors
    v <- names(d@error_text)[nzchar(d@error_text)]
    new <- text[match(paste(v, "~~", v), tab$id), g]
    if (length(v) > 0) {
      d <- path_relabel(d, paste0(path_error_label_mark, "e_", v), unname(new))
    }
    gone <- intersect(tab$id[is.na(tab$text[, g])], names(d@recipes))
    if (length(gone) > 0) omit(d, c(gone)) else d
  })
  list(diagrams = stats::setNames(out, tab$names), table = tab)
}

# The same change in every group (or in some), by status, id, or keyword
restyle_groups <- function(g, id, ..., group = names(g$diagrams)) {
  if (id[1] %in% c("equal", "free", "fixed")) id <- g$table$id[g$table$status == id[1]]
  for (n in group) {
    d <- g$diagrams[[n]]
    here <- if (all(id %in% g$table$id)) intersect(id, names(d@recipes)) else id
    if (length(here) > 0) g$diagrams[[n]] <- restyle(d, c(here), ...)
  }
  g
}

change_groups <- function(g, f, ...) {
  g$diagrams <- lapply(g$diagrams, f, ...)
  g
}

# Facets: every layer's data gets the group it belongs to
plot_groups <- function(g, ..., nrow = NULL) {
  p <- ggdiagram(...)
  for (n in names(g$diagrams)) {
    layers <- (ggdiagram(...) + g$diagrams[[n]])$layers
    for (l in layers) {
      l$data$.group <- factor(n, names(g$diagrams))
      p <- p + l
    }
  }
  p + ggplot2::facet_wrap(~.group, nrow = nrow)
}

# One diagram with every group's estimate on each path, once if held equal
combined_diagram <- function(fit, estimates = "std.all", sep = " / ", signif = FALSE, ...) {
  tab <- group_table(fit, estimates, signif)
  text <- apply(tab$text, 1, \(x) {
    if (all(is.na(x) | !nzchar(x))) return("")
    x[is.na(x)] <- "\u2013"
    if (length(unique(x)) == 1) x[1] else paste(x, collapse = sep)
  })
  k <- tab$status == "equal"
  list(diagram = group_base(tab, unname(text), ...), table = tab)
}
