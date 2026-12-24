# Prototype: the ways path diagrams draw residuals (2026-12-23).
#
#   fit <- lavaan::sem(model, data)
#   residual_diagram(fit)                                # loops, as now
#   residual_diagram(fit, draw = "arrow", name = "greek")
#   residual_diagram(fit, notation = "amos")
#
# Run from the package folder, after devtools::load_all().
#
# Six choices, each its own argument; `notation` sets several at once:
#   draw       "loop", "node", "arrow", or "none"
#   name       what stands at the start of an arrow, or in a node: "none",
#              "e" (e1, e2, ...), "ed" (E1, D1), "greek", or a function of
#              the table that residual_table() makes
#   show       the number: "variance", "root" (the path from an error whose
#              variance is 1), "r2", "symbol", or "none"
#   at         where the number goes: "beside" the error, "inside" the node,
#              "loop" (on a loop on the node), "path", or "corner" of the
#              variable
#   ones       TRUE to write the 1 on each error's path
#   on         which variables: "endogenous", "outcomes" (not indicators), or
#              names
#   exogenous  FALSE to leave out the variances of exogenous variables

residual_notations <- list(
  ram = list(draw = "loop"),
  lisrel = list(draw = "arrow", name = "greek", show = "none"),
  amos = list(draw = "node", name = "e", ones = TRUE, exogenous = "corner"),
  amos_std = list(draw = "node", name = "e", show = "r2", at = "corner", exogenous = FALSE),
  eqs = list(draw = "arrow", name = "ed", show = "none"),
  mplus = list(draw = "arrow", name = "none"),
  wright = list(draw = "arrow", name = "e", show = "root", at = "path"),
  article = list(draw = "node", name = "none", at = "inside", on = "outcomes", exogenous = FALSE)
)

# One row for each endogenous variable, in the order of the diagram
residual_table <- function(d) {
  pt <- d@data
  to <- union(pt$rhs[pt$op == "=~"], pt$lhs[pt$op == "~"])
  outcome <- pt$lhs[pt$op == "~"]
  latent <- pt$lhs[pt$op == "=~"]
  v <- d@layout$id[d@layout$id %in% to]
  # indicators of an endogenous factor are LISREL's y variables
  factor_of <- pt$lhs[pt$op == "=~"][match(v, pt$rhs[pt$op == "=~"])]
  k <- match(paste(v, v), ifelse(pt$op == "~~", paste(pt$lhs, pt$rhs), NA))
  kind <- ifelse(v %in% outcome, "outcome", "indicator")
  side <- ifelse(kind == "outcome", "zeta", ifelse(factor_of %in% outcome, "epsilon", "delta"))
  number <- \(g) stats::ave(seq_along(v), g, FUN = seq_along)
  std <- if ("std.all" %in% names(pt)) pt$std.all[k] else NA_real_
  data.frame(
    v = v, kind = kind, latent = v %in% latent, side = side,
    number = seq_along(v), number_of_kind = number(kind), number_of_side = number(side),
    std = std
  )
}

residual_names <- function(tb, name) {
  if (is.function(name)) {
    return(name(tb))
  }
  letters <- c(delta = "\u03b4", epsilon = "\u03b5", zeta = "\u03b6")
  switch(
    name,
    none = rep("", nrow(tb)),
    e = paste0("*e*~", tb$number, "~"),
    ed = paste0(ifelse(tb$latent, "D", "E"), tb$number_of_kind),
    greek = paste0("*", letters[tb$side], "*~", tb$number_of_side, "~")
  )
}

residual_diagram <- function(
  model,
  notation = NULL,
  draw = "loop",
  name = "none",
  show = "variance",
  at = "beside",
  ones = FALSE,
  on = "endogenous",
  exogenous = TRUE,
  ...
) {
  if (!is.null(notation)) {
    # what is given with `notation` wins over what it sets
    given <- as.list(match.call())[-1]
    set <- residual_notations[[notation]]
    set <- set[setdiff(names(set), names(given))]
    list2env(set, environment())
  }
  # An arrow with nothing at its start is an arrow from an error node that is
  # not drawn: only large enough for its letter.
  bare <- draw == "arrow"
  size <- if (!bare) 0.45 else if (identical(name, "none")) 0.02 else 0.3
  # room for a shaft, and for a number on it
  sep <- if (ones || at == "path") 1.6 else 1.1
  error <- if (bare) {
    redefault(ob_circle, radius = size, color = NA, fill = NA)
  } else {
    redefault(ob_circle, radius = size)
  }
  d <- ob_path_diagram(
    model,
    residuals = switch(draw, loop = "variance", none = "none", "error"),
    error = error,
    error_sep = sep,
    ...
  )
  tb <- residual_table(d)
  chosen <- switch(on[1], endogenous = tb$v, outcomes = tb$v[tb$kind == "outcome"], on)
  variance_id <- \(v) paste(v, "~~", v)

  # the number shown for each residual
  text <- if (draw %in% c("node", "arrow")) d@error_text[tb$v] else NULL
  number <- switch(
    show,
    variance = text,
    root = round_probability(sqrt(tb$std), accuracy = 0.01),
    r2 = round_probability(1 - tb$std, accuracy = 0.01),
    symbol = paste0("*", ifelse(tb$latent, "\u03c8", "\u03b8"), "*~", tb$number, "~"),
    none = rep("", nrow(tb))
  )

  if (draw %in% c("node", "arrow")) {
    letter <- residual_names(tb, name)
    d@error_text <- stats::setNames(if (at == "beside") number else rep("", nrow(tb)), tb$v)
    d@error_labels <- path_error_labels(d)
    if (bare && !is.null(d@error_labels)) {
      # the labels take the (missing) color of the node
      d@error_labels@color <- "black"
    }
    if (at == "inside") {
      letter <- number
    }
    ids <- paste0("e_", tb$v)
    errors <- d@errors
    errors@label <- ob_label(letter[match(errors@id, ids)], center = errors@center, fill = NA, size = 12)
    d@errors <- errors
    if (at == "loop") {
      for (i in seq_len(nrow(tb))) {
        d@recipes[[variance_id(tb$v[i])]] <- list(
          maker = "variance", role = "variance", vars = tb$v[i], on_error = TRUE,
          args = list(label = number[i], id = variance_id(tb$v[i]), looseness = 3.2),
          settings = list()
        )
      }
      d <- path_rebuild(d, variance_id(tb$v))
    }
    d <- restyle(d, "error paths", resect = 1)
    on_path <- if (ones) rep("1", nrow(tb)) else if (at == "path") number
    if (!is.null(on_path)) {
      ids <- paste0("e_", tb$v, " -> ", tb$v)
      for (i in seq_along(ids)) {
        d@recipes[[ids[i]]]$args$label <- path_label(on_path[i])
      }
      d <- path_rebuild(d, ids)
    }
    drop <- setdiff(tb$v, chosen)
    if (length(drop) > 0) {
      d <- omit(d, paste0("e_", drop))
    }
  } else if (draw == "loop") {
    drop <- setdiff(tb$v, chosen)
    if (length(drop) > 0) {
      d <- omit(d, variance_id(drop))
    }
  }

  # the variances of exogenous variables, and what goes at a corner
  corner <- NULL
  exo <- setdiff(d@layout$id, tb$v)
  loops <- intersect(variance_id(exo), names(d@recipes))
  if (!isTRUE(exogenous) && length(loops) > 0) {
    if (identical(exogenous, "corner")) {
      corner <- vapply(loops, \(i) as.character(d@variances[i]@label@label), character(1))
      names(corner) <- vapply(loops, \(i) d@recipes[[i]]$vars, character(1))
    }
    d <- omit(d, loops)
  }
  if (at == "corner") {
    corner <- c(corner, stats::setNames(number, tb$v)[chosen])
  }
  list(diagram = d, corner = corner)
}

# Numbers at the upper right of their variables: inside the corner of a box, so
# that they are clear of arrows and other boxes, and outside a circle
corner_labels <- function(r) {
  if (is.null(r$corner)) {
    return(NULL)
  }
  lay <- r$diagram@layout
  is_latent <- \(v) lay$type[match(v, lay$id)] == "latent"
  purrr::imap(r$corner, \(text, v) {
    node <- path_node(r$diagram, v)
    ob_label(
      text,
      center = node@point_at(degree(45)),
      hjust = if (is_latent(v)) 0 else 1,
      vjust = if (is_latent(v)) 0 else 1,
      fill = NA,
      size = 11
    )
  }) |>
    unname() |>
    bind()
}

plot_residuals <- function(r, title = NULL) {
  p <- ggdiagram(font_size = 13) + r$diagram
  if (!is.null(r$corner)) {
    p <- p + corner_labels(r)
  }
  p + ggplot2::labs(title = title) + ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
}
