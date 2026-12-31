# Coloring path diagrams by construct, role, or variable ----

path_color_choices <- c("construct", "role", "variable", "none")

#' Color the variables of a path diagram, and the connectors that go with them
#'
#' Parts whose makers gave them colors of their own are left as they are.
#' @param x a path diagram
#' @param by as `color_by` of ob_path_diagram()
#' @keywords internal
#' @noRd
path_color_by <- function(x, by = NULL, call = rlang::caller_env()) {
  theme <- theme_now()
  if (identical(by, "none") || (is.null(by) && is.null(theme))) {
    return(x)
  }
  # colors were asked for without a theme: those of one that suits the page
  theme <- theme %||% color_theme(if (is_dark(paper_color())) "slate" else "ocean")
  constructs <- path_constructs(x@data, x@layout)
  if (is.null(by)) {
    enough <- length(constructs) > 1 && length(constructs) <= length(theme@colors)
    by <- if (enough) "construct" else "role"
  }
  if (by == "role") {
    return(path_color_roles(x, theme, call = call))
  }
  ids <- if (by == "construct") constructs else x@layout$id
  if (length(ids) > length(theme@colors)) {
    what <- if (by == "construct") "latent variables with indicators" else "variables"
    cli::cli_abort(
      c(
        "{.code color_by = \"{by}\"} needs a color for each of the {length(ids)} {what}, but the theme {.val {theme@name}} has {length(theme@colors)}.",
        i = "Many colors are hard to tell apart. Use {.code color_by = \"role\"}, or make a theme with more {.arg colors} with {.fn color_theme}."
      ),
      call = call
    )
  }
  colors <- stats::setNames(theme@colors[seq_along(ids)], ids)
  path_deferred(x, call = call, \(x) {
    if (by == "construct") {
      path_color_constructs(x, colors, call = call)
    } else {
      path_color_variables(x, colors, call = call)
    }
  })
}

#' The latent variables and composites that color their indicators
#'
#' Those with observed indicators, except the general factor of a bifactor
#' model, which has all the indicators.
#' @keywords internal
#' @noRd
path_constructs <- function(pt, lay) {
  observed <- lay$id[lay$type == "observed"]
  ids <- unique(pt$lhs[pt$op %in% path_indicator_ops & pt$rhs %in% observed])
  setdiff(intersect(ids, lay$id), path_general_factor(pt))
}

# A construct, its indicators, and the loadings between them (PATH-16). An
# indicator of several constructs is neutral, and its loadings are not.
path_color_constructs <- function(x, colors, call) {
  ld <- x@data[x@data$op %in% path_indicator_ops & x@data$lhs %in% names(colors), , drop = FALSE]
  shared <- unique(ld$rhs[duplicated(ld$rhs)])
  for (v in names(colors)) {
    own <- setdiff(ld$rhs[ld$lhs == v], c(shared, names(colors)))
    x <- path_color_nodes(x, v, page_tint(colors[[v]], 0.3), colors[[v]], call)
    x <- path_color_nodes(x, own, page_tint(colors[[v]], 0.15), colors[[v]], call)
    x <- path_color_connectors(x, colors[[v]], call, \(r) {
      (r$role == "loading" && r$vars[1] == v) ||
        (path_is_variance(r) && r$vars[1] %in% c(v, own))
    })
  }
  x
}

# A variable, its variance, and the paths from it
path_color_variables <- function(x, colors, call) {
  for (v in names(colors)) {
    x <- path_color_nodes(x, v, page_tint(colors[[v]], 0.25), colors[[v]], call)
    x <- path_color_connectors(x, colors[[v]], call, \(r) {
      (r$role %in% c("loading", "regression", "moderation") || path_is_variance(r)) &&
        path_arrow_vars(r)[1] == v
    })
  }
  x
}

# In a model with latent variables, they are what stands out. In others,
# variables that only predict and variables that are only predicted do.
path_color_roles <- function(x, theme, call) {
  roles <- x@variables
  has_latent <- any(roles$role %in% c("factor", "composite"))
  second <- if (has_latent) c("factor", "composite") else "predictor"
  third <- if (!has_latent) {
    setdiff(roles$id[roles$role == "outcome"], path_predictors(x))
  }
  main <- theme@fill
  if (is.null(theme_now())) {
    # (with a theme, they have it already)
    x <- path_color_nodes(x, roles$id, main, NULL, call)
  }
  x <- path_color_nodes(x, roles$id[roles$role %in% second], theme@second, NULL, call, over = main)
  path_color_nodes(x, third, theme@third, NULL, call, over = main)
}

# The variables that predict others
path_predictors <- function(x) {
  unique(unlist(lapply(unname(x@recipes), \(r) {
    if (r$role %in% c("regression", "moderation")) r$vars[1]
  })))
}

# Is a connector the variance of a variable, and not of its error?
path_is_variance <- function(r) {
  r$role == "variance" && !isTRUE(r$on_error)
}

#' Color nodes that have the default colors
#' @param ids of the nodes
#' @param fill,color their new colors (`NULL` for no change)
#' @param over a fill that was a default until now
#' @keywords internal
#' @noRd
path_color_nodes <- function(x, ids, fill, color, call, over = NULL) {
  first <- diagram_option("fill")
  fills <- c(over, first)
  for (id in ids) {
    node <- path_whole_node(x, id)
    settings <- list()
    now <- node@fill
    if (length(now) == 0 || (is.na(now) && is.null(first)) || now %in% fills) {
      settings$fill <- fill
    }
    if (!is.null(color) && (length(node@color) == 0 || node@color %in% diagram_option("ink"))) {
      settings$color <- color
    }
    if (length(settings) == 0) {
      next
    }
    x <- path_restyle_chosen(x, id, settings, call = call)
    # (text in the ink of an option is made readable when it is drawn)
    if (is.null(given_ink()) && !is.null(settings$fill) &&
      S7::S7_inherits(node@label, ob_label) && is_dark(settings$fill)) {
      label <- paste0(path_label_mark, id)
      x <- path_restyle_chosen(x, label, list(color = "white"), call = call)
    }
  }
  x
}

#' Color connectors that have the default color
#' @param which a function of a recipe: is it one to color?
#' @keywords internal
#' @noRd
path_color_connectors <- function(x, color, call, which) {
  ids <- names(Filter(which, x@recipes))
  # (taken apart once, not for each connector)
  objects <- unlist(
    lapply(c("paths", "variances", "covariances"), \(part) part_objects(S7::prop(x, part))),
    recursive = FALSE
  )
  plain <- Filter(\(i) {
    o <- Find(\(o) i %in% o@id, objects)
    if (!is.null(o) && length(o@id) > 1) {
      o <- o[i]
    }
    !is.null(o) && length(unlist(o@gradient)) == 0 && all(o@color %in% diagram_option("ink"))
  }, ids)
  if (length(plain) == 0) {
    return(x)
  }
  path_restyle_chosen(x, plain, list(color = color), call = call)
}

#' A light version of a color, for a fill (a dark one, on a dark page)
#' @param share how much of the color it has. The rest is the page's.
#' @keywords internal
#' @noRd
page_tint <- function(color, share) {
  mix_colors(paper_color(), color, share)
}

#' `share` of `color` in `from`
#' @keywords internal
#' @noRd
mix_colors <- function(from, color, share) {
  mix <- grDevices::colorRamp(c(from, color))(share)
  grDevices::rgb(mix, maxColorValue = 255)
}
