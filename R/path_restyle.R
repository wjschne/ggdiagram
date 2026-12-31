# restyle ----

#' Change parts of a path diagram
#'
#' Changes chosen parts of a diagram made by [ob_path_diagram()], as
#' described here, or by [ob_graph()], whose parts are chosen as its help
#' page describes.
#'
#' Rebuilds chosen paths, variances, or covariances of a diagram made by
#' [ob_path_diagram()] with new settings, keeping everything else (their ends,
#' labels, and placement, and all other parts) as it was. Settings are
#' passed to the function that made each part ([connect()],
#' [ob_variance()], or [ob_covariance()], or the functions given to
#' [ob_path_diagram()]), so they can be any of its arguments or style
#' properties, such as `looseness`, `color`, `linetype`, or `label`.
#'
#' Changes made by hand to the chosen parts (e.g., with `@color`) are
#' replaced, because the parts are rebuilt. Other parts keep them.
#'
#' A setting that is a vector with one value for each chosen part gives
#' each part its own value, in the order the parts were chosen (e.g.,
#' `restyle(dg, "latent variances", color = c("red", "gold", "blue"))`).
#' For settings whose value for one part is itself a vector (`gradient`,
#' `shade`, `pattern`, `shadow`, `label.margin`, and `label.padding`), give
#' a list with one for each part (e.g., `gradient = list(c("red", "gold"),
#' c("red", "blue"))`); a vector is one value for all.
#'
#' Variables (latent and observed variables, error nodes, and intercept
#' triangles) can be chosen too, by name or with keywords such as
#' `"latent"`. Their settings are set on them as `@` would set them (e.g.,
#' `fill`, `color`, `linewidth`, or `label`), so they must be properties of
#' the variables; a setting with one value for each chosen variable gives
#' each its own, in the order they were chosen. Settings that change their
#' size or shape (e.g., `radius`, or `a` and `b` for observed variables)
#' redraw the paths, variances, and covariances attached to them. Variables
#' are moved with [place()], not with `restyle()`. When variables and other
#' parts are chosen together, every setting must be a property of the
#' variables.
#'
#' Labels are chosen with label keywords: `"latent labels"`,
#' `"composite labels"`, `"observed labels"`, and `"node labels"` for the names of variables; `"path
#' labels"`, `"loading labels"`, `"weight labels"`, `"regression labels"`, `"intercept
#' labels"`, `"variance labels"`, `"covariance labels"`, `"significant
#' labels"`, and `"nonsignificant labels"` for estimates;
#' and `"error labels"` for the residual variances beside error nodes. Their
#' settings are properties of [ob_label()] (e.g., `color`, `size`, `fill`,
#' or `fontface`), and are kept when the parts are redrawn (e.g., by
#' [place()]). `label` sets their text: text (one for all, or one for
#' each label chosen), or a function (or formula) given the text of the
#' chosen labels that are shown and returning their new text (e.g.,
#' `restyle(dg, "regression labels", label = replace_greek_text)`). A
#' `position` (along the path, from its start) takes the labels out of an
#' alignment from [align_labels()], which the labels of loadings have by
#' default. `NA`
#' keeps a label's text. The new text is kept when the diagram is redrawn,
#' but the layout does not make room for it; to have it do so, give the
#' function as `path_labels` in [ob_path_diagram()]. The text of a variable's
#' label can also be changed by choosing the variable (e.g.,
#' `restyle(dg, "visual", label = "Visual")`).
#'
#' The ends of paths and covariances can be set with `from` and `to` as
#' anchors of their nodes: a named point of the node, such as `"north"` or
#' `"northeast"`, or an angle, as a number of degrees, a [degree()],
#' [radian()], or [turn()], or a name such as `"left"`. Anchors are found
#' on the node whenever the part is rebuilt, so they follow the node when
#' it is moved with [place()]. (A point, such as `dg@observed["x1"]@north`,
#' can be given too, but stays where it is.) For a covariance, `from` is
#' the first variable of its `id` and `to` the second.
#'
#' Error nodes take `where`, the side of their variable they are on (a
#' number of degrees, an angle, or a name such as `"left"`; `NA` returns
#' them to the outer side), and `sep` (between edges) or `spacing` (between
#' centers), their distance from it (e.g., `restyle(dg, "e_x1", where =
#' "left", sep = 1)`). The residual variance beside each one moves with it,
#' and both are kept when the diagram is redrawn (e.g., by [place()]).
#' @param x a diagram made by [ob_path_diagram()] or [ob_graph()]
#' @param id which parts to change, as one of:
#'
#'   * their `id`s, in lavaan syntax (e.g., `"visual =~ x1"`, `"x4 ~ x1"`,
#'     `"visual ~~ visual"`, `"visual ~~ textual"`, or `"e_x1 -> x1"` for a
#'     path from an error node), as a character vector;
#'   * the names of variables (e.g., `"visual"`, `"x1"`, `"e_x1"` for an
#'     error node, or `"1_x1"` for an intercept triangle);
#'   * one or more of these keywords: `"paths"` (all loadings, regressions,
#'     and paths from error nodes and moderators), `"loadings"`,
#'     `"weights"` (the arrows from indicators to composites),
#'     `"regressions"`, `"moderations"` (the arrows of moderators), `"error
#'     paths"`, `"score paths"` (the arrows to the scores of a two-level
#'     lavaan model), `"intercepts"` (the paths from intercept triangles),
#'     `"variances"`, `"latent variances"`, `"composite variances"`,
#'     `"observed variances"`,
#'     `"covariances"`, `"significant"`, `"nonsignificant"` (loadings,
#'     regressions, and moderations by their p-values at the .05 level; see
#'     [nonsignificant_paths()]); for variables, `"latent"`,
#'     `"composites"`, `"observed"`, `"error
#'     nodes"`, `"intercept nodes"`, and `"nodes"` (all of them); and for
#'     labels, the label keywords below, or the label of one part, its `id`
#'     followed by `" label"` (e.g., `"visual =~ x1 label"`, `"visual
#'     label"`, or `"e_x1 label"` for the residual variance beside an error
#'     node). Keywords can be mixed with `id`s
#'     in a character vector. A variable named like a keyword (e.g.,
#'     `"latent"`) is changed with `@`;
#'   * a <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the `id`s
#'     of paths, variances, and covariances (not variables), such as
#'     `starts_with("speed =~")` (the loadings of `speed`),
#'     `ends_with("~~ x1")`, `contains("=~") & !starts_with("g =~")`, or
#'     `all_of(my_ids)`. Keywords cannot be used inside a selection;
#'   * parts chosen by their place in the model, with [indicators_of()],
#'     [loadings_of()], [paths_to()], [variances_of()], [labels_of()], and
#'     the other relationship selectors (e.g., `loadings_of("visual",
#'     primary = FALSE)`, or `indicators_of("visual") |> labels_of()`),
#'     alone or with names, ids, and keywords in `c()`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> new settings, passed to
#'   the function that makes each part, or set on the chosen variables. A
#'   `label` can be text (one for all, or one for each chosen part, where `NA`
#'   keeps the text a part has), a function or formula given the text of all
#'   the chosen labels (e.g., `label = \(x) paste0(x, "*")`), an [ob_label()],
#'   or `character(0)` for no label.
#' @param group in a path diagram with several groups, the names of the groups
#'   to change; `NULL` for all of them. There, the keywords `"equal"`,
#'   `"fixed"`, and `"free"` (and `"equal labels"`, and so on) choose
#'   parameters by how they differ across groups (see [ob_path_diagram()]).
#'   In a diagram of several models, the names of models. There, the keywords
#'   `"missing"` and `"differing"` (and their labels) choose the paths that a
#'   model does not have, and those that not every model has.
#' @returns the diagram, with the chosen parts rebuilt
#' @seealso [ob_path_diagram()]
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' visual ~~ textual
#' "
#' dg <- ob_path_diagram(model)
#'
#' # taller variance loops on the latent variables
#' dg <- restyle(dg, "latent variances", looseness = 2)
#'
#' # the loadings of textual, with a tidyselect helper
#' dg <- restyle(dg, starts_with("textual =~"), color = "firebrick")
#'
#' # the indicators of visual, chosen by their place in the model
#' dg <- restyle(dg, indicators_of("visual"), fill = "#FFF2E8")
#'
#' # one loading, by its id, which ends at the north anchor of x1, and a
#' # covariance that leaves visual at 30 degrees
#' dg <- restyle(dg, "visual =~ x1", to = "north", linewidth = 1)
#' dg <- restyle(dg, "visual ~~ textual", from = degree(30))
#'
#' # variables: a fill for each latent variable, and a new label
#' dg <- restyle(dg, "latent", fill = c("#DEEFEC", "#FFF2E8"))
#' dg <- restyle(dg, "visual", label = "Visual")
#'
#' # labels: bold names
#' dg <- restyle(dg, "latent labels", fontface = "bold")
#' ggdiagram(font_size = 14) + dg
restyle <- function(x, id, ..., group = NULL) {
  is_graph <- S7::S7_inherits(x, ob_graph)
  if (!is_graph && !S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram} or {.fn ob_graph}, not {.obj_type_friendly {x}}."
    )
  }
  settings <- rlang::list2(...)
  if (length(settings) > 0 && (is.null(names(settings)) || any(!nzchar(names(settings))))) {
    cli::cli_abort("Every setting in {.arg ...} must be named (e.g., {.code looseness = 2}).")
  }
  # colors made with class_color() are vectors of colors too, one for each
  # chosen part
  settings <- lapply(settings, \(v) {
    if (S7::S7_inherits(v, class_color)) c(v@color) else v
  })
  call <- rlang::current_env()
  id <- rlang::enquo(id)
  if (is_graph) {
    if (!is.null(group)) {
      cli::cli_abort("{.arg group} is only for diagrams made by {.fn ob_path_diagram}.")
    }
    return(graph_restyle(x, id, settings, call = call))
  }
  path_in_groups(x, group = group, call = call, f = \(x) {
    chosen <- path_select(x, id, nodes = TRUE, call = call)
    path_deferred(x, \(x) path_restyle_chosen(x, chosen, settings, call = call), call = call)
  })
}

#' Restyle parts already chosen (ids as path_select() gives them).
#' `style` holds settings from a style (in restyle_each()), each applied
#' only to the parts that take it; `settings` override them and are applied
#' to every chosen part.
#' @keywords internal
#' @noRd
path_restyle_chosen <- function(x, chosen, settings, style = list(), call = rlang::caller_env()) {
  settings <- path_present_settings(settings, chosen)
  style <- style[setdiff(names(style), names(settings))]
  with_style <- function(takes) c(style[intersect(names(style), takes)], settings)
  is_label <- startsWith(chosen, path_label_mark) |
    startsWith(chosen, path_error_label_mark)
  if (any(is_label)) {
    x <- path_restyle_labels(
      x, chosen[is_label],
      with_style(S7::prop_names(ob_label("a"))),
      call = call
    )
  }
  chosen <- chosen[!is_label]
  node_ids <- path_node_ids(x)
  is_node <- chosen %in% unlist(node_ids, use.names = FALSE)
  if (any(is_node) && length(style) == 0) {
    x <- path_restyle_nodes(x, chosen[is_node], settings, call = call)
  } else if (any(is_node)) {
    for (part in names(node_ids)) {
      k <- chosen[is_node & chosen %in% node_ids[[part]]]
      if (length(k) > 0) {
        takes <- S7::prop_names(S7::prop(x, part))
        x <- path_restyle_nodes(x, k, with_style(takes), call = call)
      }
    }
  }
  connectors <- chosen[!is_node]
  if (length(style) > 0 && length(connectors) > 0) {
    # connectors grouped by the style properties they take
    takes <- lapply(connectors, \(i) {
      o <- path_connector_object(x, i)
      if (is.null(o)) style_prop_names else intersect(style_prop_names, S7::prop_names(o))
    })
    key <- vapply(takes, \(t) paste(sort(intersect(t, names(style))), collapse = ","), character(1))
    for (g in unique(key)) {
      x <- path_restyle_chosen(
        x, connectors[key == g],
        with_style(takes[[match(g, key)]]),
        call = call
      )
    }
    return(x)
  }
  if (length(connectors) == 0) {
    return(x)
  }
  if (is_label_text(settings$label)) {
    x <- path_relabel(x, paste0(path_label_mark, connectors), settings$label, call = call)
    settings$label <- NULL
    if (length(settings) == 0) {
      return(x)
    }
  }
  x <- path_note_by_hand(x, connectors)
  # one value for each chosen connector gives each its own, in the order
  # they were chosen; anything else goes to each whole
  n <- length(connectors)
  each <- each_has_own(settings, n)
  for (i in seq_len(n)) {
    s <- settings
    s[each] <- lapply(settings[each], \(v) v[[i]])
    r <- drop_by_hand(x@recipes[[connectors[i]]], s)
    r$settings[names(s)] <- s
    x@recipes[[connectors[i]]] <- r
  }
  # making the connectors is what checks their settings, so they do not wait
  path_defer$now <- TRUE
  path_rebuild(x, connectors)
}

#' Restyle a path diagram once for each item
#'
#' Calls [restyle()] once for each item of `.over`, with `.x` standing for
#' the item (and `.y` for its id or name) in `id` and in the settings, so
#' that one call styles many groups of parts, each its own way (e.g., each
#' factor's loadings in the factor's color).
#'
#' `.over` can be:
#'
#' * parts of the diagram, chosen as in [restyle()]: names, ids,
#'   keywords such as `"latent"`, or relationship selectors such as
#'   `indicators_of("visual")`. `.x` is one node (e.g., an [`ob_circle`] with
#'   its `id` and `fill`) or connector, as the diagram has it at this step,
#'   and `.y` its id.
#' * an [ob_style()] with an `id` for each style. `.x` is one style and
#'   `.y` its id. Its properties are set on the parts chosen, each only on
#'   the parts that take it (e.g., `fill` on nodes but not on paths);
#'   settings in `...` override them.
#' * a [class_color()] with ids, or another object with ids. `.x` is one of
#'   them, and `.y` its id.
#' * a named vector (e.g., `c(visual = "red", speed = "blue")`). `.x` is
#'   one value and `.y` its name.
#'
#' When the items are connectors (e.g., `.over = "covariances"`), `.from`
#' and `.to` are the nodes each joins, as the diagram has them at this
#' step: the node a path starts at and the one it points to, a
#' covariance's two variables in the order of its id, or a variance's node
#' twice. For other items they are `NULL`. So
#' `restyle_each(dg, "covariances", gradient = c(.from@color, .to@color))`
#' fades each covariance from the color of one variable to the other's.
#'
#' Relationship selectors take a node as well as a name, so
#' `loadings_of(.x)` is the loadings of the node `.x`.
#' @param x a diagram made by [ob_path_diagram()]
#' @param .over the items, as described above
#' @param id the parts to restyle for each item, written as in [restyle()]
#'   and using `.x`, `.y`, `.from`, and `.to` (e.g., `loadings_of(.x)`). Not given, the part
#'   (or name) `.y` itself.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> settings, as in
#'   [restyle()], using `.x`, `.y`, `.from`, and `.to` (e.g., `color =
#'   .x@fill`)
#' @param group in a diagram with several groups, the names of the groups to
#'   change; `NULL` for all of them. In each group, `.x`, `.from`, and `.to`
#'   are the parts of its own diagram.
#' @returns the diagram, with the chosen parts rebuilt
#' @seealso [restyle()], [path_selectors], and the
#'   [Path Diagrams from lavaan Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html)
#'   article, which restyles with styles that have ids and with the labels of
#'   each factor's loadings
#' @export
#' @examples
#' model <- "
#' visual  =~ x1 + x2 + x3
#' textual =~ x4 + x5 + x6
#' "
#' fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#'
#' # each factor and its loadings in the factor's color, and each covariance
#' # fading from one factor's color to the other's
#' factor_colors <- c(visual = "#A41E35", textual = "#AD7422")
#' dg <- ob_path_diagram(fit) |>
#'   restyle_each(factor_colors, c(.y, loadings_of(.y)), color = .x) |>
#'   restyle_each("covariances", gradient = c(.from@color, .to@color))
#' ggdiagram(font_size = 14) + dg
restyle_each <- function(x, .over, id, ..., group = NULL) {
  call <- rlang::current_env()
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  over_quo <- rlang::enquo(.over)
  id_quo <- rlang::enquo(id)
  dots <- rlang::enquos(...)
  if (length(dots) > 0 && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    cli::cli_abort("Every setting in {.arg ...} must be named (e.g., {.code color = .x}).", call = call)
  }
  # connectors are rebuilt once, after every item (path_deferred())
  path_in_groups(x, group = group, call = call, f = \(x) path_deferred(x, \(x) {
    items <- path_each_items(x, over_quo, call = call)
    for (i in seq_along(items$x)) {
      item <- items$x[[i]]
      y <- items$y[[i]]
      # the nodes a connector joins, as the diagram has them now
      ends <- if (is.character(y) && y %in% names(x@recipes)) path_connector_ends(x, y) else list(NULL, NULL)
      pronouns <- list(.x = item, .y = y, .from = ends[[1]], .to = ends[[2]])
      ids <- if (rlang::quo_is_missing(id_quo)) {
        if (is.null(y) || !is.character(y)) {
          cli::cli_abort(
            c(
              "{.arg id} must be given when the items of {.arg .over} have no ids or names.",
              i = "Name the items (e.g., {.code c(visual = \"red\")}), or give {.arg id} (e.g., {.code loadings_of(.x)})."
            ),
            call = call
          )
        }
        y
      } else {
        mask <- c(pronouns, list(all_of = function(x) x), path_selector_mask(path_known$base %||% x))
        v <- tryCatch(rlang::eval_tidy(id_quo, data = mask), error = function(e) e)
        if (inherits(v, "error")) {
          cli::cli_abort(
            "{.arg id} could not be evaluated for item {i} of {.arg .over}.",
            parent = v,
            call = call
          )
        }
        v
      }
      chosen <- path_select(x, rlang::quo(!!ids), nodes = TRUE, call = call)
      settings <- lapply(dots, \(q) rlang::eval_tidy(q, data = pronouns))
      settings <- lapply(settings, \(v) {
        if (S7::S7_inherits(v, class_color)) c(v@color) else v
      })
      style <- if (S7::S7_inherits(item, ob_style)) {
        st <- get_non_empty_props(item)
        st[setdiff(names(st), "id")]
      } else {
        list()
      }
      x <- path_restyle_chosen(x, chosen, settings, style = style, call = call)
    }
    x
  }, call = call))
}

#' The items of restyle_each()'s `.over`, as a list of `x` (the items) and
#' `y` (their ids or names)
#' @keywords internal
#' @noRd
path_each_items <- function(x, quo, call) {
  value <- path_eval_names(quo, path_known$base %||% x)
  if (is.null(value) || (is.character(value) && is.null(names(value)) && !S7::S7_inherits(value))) {
    chosen <- path_select(x, quo, nodes = TRUE, call = call)
    is_label <- startsWith(chosen, path_label_mark) |
      startsWith(chosen, path_error_label_mark)
    if (any(is_label)) {
      cli::cli_abort(
        c(
          "{.arg .over} must choose variables or connectors, not labels.",
          i = "Choose the parts, and their labels in {.arg id} (e.g., {.code labels_of(.x)})."
        ),
        call = call
      )
    }
    node_ids <- path_node_ids(x)
    items <- lapply(chosen, \(i) {
      part <- names(node_ids)[vapply(node_ids, \(n) i %in% n, logical(1))]
      if (length(part) > 0) S7::prop(x, part[1])[i] else path_connector_object(x, i)
    })
    return(list(x = items, y = as.list(chosen)))
  }
  if (S7::S7_inherits(value, ob_style)) {
    return(list(x = style_unbind(value), y = as.list(value@id)))
  }
  if (S7::S7_inherits(value, class_color)) {
    n <- length(c(value@color))
    ids <- if (length(value@id) == n) value@id else NULL
    return(list(x = lapply(seq_len(n), \(i) value[i]), y = if (is.null(ids)) as.list(rep(list(NULL), n)) else as.list(ids)))
  }
  if (S7::S7_inherits(value) && S7::prop_exists(value, "id")) {
    parts <- unbind(value)
    return(list(x = parts, y = lapply(parts, \(p) p@id)))
  }
  if (is.atomic(value) || is.list(value)) {
    nm <- names(value)
    return(list(
      x = as.list(value),
      y = if (is.null(nm)) rep(list(NULL), length(value)) else as.list(nm)
    ))
  }
  cli::cli_abort(
    "{.arg .over} must be parts of the diagram, an {.fn ob_style}, a {.fn class_color}, or a vector, not {.obj_type_friendly {value}}.",
    call = call
  )
}

#' The nodes at the two ends of connector `id`: for a path, the node it
#' starts at and the one it points to (an error node or intercept triangle
#' for their paths); for a variance, the same node twice; for a
#' covariance, its two variables in the order of its id
#' @keywords internal
#' @noRd
path_connector_ends <- function(x, id) {
  r <- x@recipes[[id]]
  vars <- r$vars
  ends <- switch(
    r$role,
    error = c(paste0("e_", vars[1]), vars[1]),
    intercept = c(paste0("1_", vars[1]), vars[1]),
    variance = c(vars[1], vars[1]),
    c(vars[1], vars[length(vars)])
  )
  node_ids <- path_node_ids(x)
  lapply(ends, \(v) {
    part <- names(node_ids)[vapply(node_ids, \(n) v %in% n, logical(1))]
    if (length(part) == 0) NULL else S7::prop(x, part[1])[v]
  })
}

#' The connector (path, variance, or covariance) with id `i`, or NULL
#' @keywords internal
#' @noRd
path_connector_object <- function(x, i) {
  for (part in c("paths", "variances", "covariances")) {
    # (a list of shapes, when some of them are arcs)
    for (o in part_objects(S7::prop(x, part))) {
      if (i %in% o@id) {
        return(o[i])
      }
    }
  }
  NULL
}

# Label keywords of restyle() stand for the ids of the labelled parts with
# these marks in front, so that they are not taken for the parts themselves
path_label_mark <- "<label>"
path_error_label_mark <- "<error label>"

#' Set properties of labels chosen with restyle()
#'
#' Labels of variables and error labels are set as `@` would set them.
#' Labels of paths, variances, and covariances are made again whenever
#' their connector is, so their settings are kept with the connector's
#' recipe and applied each time (path_rebuild()). A setting with one value
#' for each chosen label gives each its own, in the order chosen.
#' @param targets marked ids (`path_label_mark` or `path_error_label_mark`
#'   in front)
#' @keywords internal
#' @noRd
path_restyle_labels <- function(x, targets, settings, call = rlang::caller_env()) {
  text <- settings$label
  settings$label <- NULL
  if (!is.null(text)) {
    x <- path_relabel(x, targets, text, call = call)
  }
  if (length(settings) == 0) {
    return(x)
  }
  fixed <- intersect(names(settings), c("center", "id"))
  if (length(fixed) > 0) {
    cli::cli_abort(
      "{.arg {fixed}} cannot be set on labels with a label keyword.",
      call = call
    )
  }
  props <- S7::prop_names(ob_label("a"))
  unknown <- setdiff(names(settings), props)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg {unknown}} {?is not a property/are not properties} of labels.",
        i = "Labels ({.cls ob_label}) have properties such as {.arg color}, {.arg size}, {.arg fill}, and {.arg fontface}."
      ),
      call = call
    )
  }
  n <- length(targets)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!is.null(v) && !(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} labels chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  each <- each_has_own(settings, n)
  setting_for <- \(i) {
    s <- settings
    s[each] <- lapply(settings[each], \(v) v[i])
    s
  }
  node_parts <- path_node_ids(x)
  x <- path_note_by_hand(x, substring(targets, nchar(path_label_mark) + 1))
  rebuild <- character(0)
  for (i in seq_len(n)) {
    s <- setting_for(i)
    if (startsWith(targets[i], path_error_label_mark)) {
      id <- substring(targets[i], nchar(path_error_label_mark) + 1)
      x@error_labels[id] <- set_label_props(x@error_labels[id], s, call)
      next
    }
    id <- substring(targets[i], nchar(path_label_mark) + 1)
    if (id %in% names(x@recipes)) {
      x@recipes[[id]] <- drop_by_hand(x@recipes[[id]], s, "label")
      x@recipes[[id]]$label_settings[names(s)] <- s
      rebuild <- c(rebuild, id)
      # a position given here wins over an alignment of the path's label
      if ("position" %in% names(s)) {
        x@alignments <- Filter(
          \(a) length(a$ids) > 0,
          lapply(x@alignments, \(a) {
            a$ids <- setdiff(a$ids, id)
            a
          })
        )
      }
      next
    }
    part <- names(node_parts)[vapply(node_parts, \(ids) id %in% ids, logical(1))][1]
    node <- S7::prop(x, part)[id]
    if (S7::S7_inherits(node@label, ob_label)) {
      node@label <- set_label_props(node@label, s, call)
      S7::prop(x, part)[id] <- node
    }
  }
  if (length(rebuild) > 0) {
    x <- path_rebuild(x, unique(rebuild), call = call)
  }
  x
}

#' Set the text of chosen labels: `text` is text (length 1, or one for each
#' label), or a function (or formula) given the text of all chosen labels
#' that are shown, as `path_labels` is. `NA` keeps a label's text. The text
#' of a connector's label is kept in its recipe, and of an error label in
#' `@error_text`, so that it is kept when the diagram is redrawn.
#' @keywords internal
#' @noRd
path_relabel <- function(x, targets, text, call = rlang::caller_env()) {
  n <- length(targets)
  is_error <- startsWith(targets, path_error_label_mark)
  ids <- ifelse(
    is_error,
    substring(targets, nchar(path_error_label_mark) + 1),
    substring(targets, nchar(path_label_mark) + 1)
  )
  x <- path_note_by_hand(x, ids[!is_error])
  node_parts <- path_node_ids(x)
  node_part <- \(id) names(node_parts)[vapply(node_parts, \(v) id %in% v, logical(1))][1]
  recipe_text <- \(lb) {
    if (S7::S7_inherits(lb, ob_label)) lb@label else if (is.character(lb) && length(lb) == 1) lb else ""
  }
  current <- vapply(seq_len(n), \(i) {
    id <- ids[i]
    if (is_error[i]) {
      return(x@error_text[[substring(id, 3)]] %||% "")
    }
    if (id %in% names(x@recipes)) {
      r <- x@recipes[[id]]
      return(recipe_text(if ("label" %in% names(r$settings)) r$settings$label else r$args$label))
    }
    node <- S7::prop(x, node_part(id))[id]
    if (S7::S7_inherits(node@label, ob_label)) node@label@label else ""
  }, character(1))
  new <- new_label_text(current, text, call = call)
  rebuild <- character(0)
  errors_changed <- FALSE
  for (i in seq_len(n)) {
    id <- ids[i]
    if (identical(new[i], current[i])) {
      next
    }
    if (is_error[i]) {
      x@error_text[[substring(id, 3)]] <- new[i]
      errors_changed <- TRUE
    } else if (id %in% names(x@recipes)) {
      x@recipes[[id]] <- path_set_text(x@recipes[[id]], new[i])
      rebuild <- c(rebuild, id)
    } else {
      part <- node_part(id)
      node <- S7::prop(x, part)[id]
      if (S7::S7_inherits(node@label, ob_label)) {
        node@label@label <- new[i]
      } else {
        node@label <- ob_label(new[i], center = node@center)
      }
      S7::prop(x, part)[id] <- node
    }
  }
  if (errors_changed) {
    x@error_labels <- path_error_labels(x)
  }
  if (length(rebuild) > 0) {
    x <- path_rebuild(x, unique(rebuild), call = call)
  }
  x
}

#' The ids of the nodes of a path diagram, by the part they are in
#' @keywords internal
#' @noRd
path_node_ids <- function(x) {
  parts <- c("latent", "composites", "observed", "errors", "intercepts")
  ids <- lapply(parts, \(part) {
    o <- S7::prop(x, part)
    if (is.null(o)) character(0) else o@id
  })
  stats::setNames(ids, parts)
}

#' Set the side (`where`) and distance (`sep` between edges, or `spacing`
#' between centers) of error nodes chosen with restyle(), and draw them and
#' what is attached to their variables again.
#' `where = NA` returns a node to its variable's outer side.
#' @keywords internal
#' @noRd
path_restyle_error_place <- function(x, ids, settings, call = rlang::caller_env()) {
  errors <- path_node_ids(x)$errors
  others <- setdiff(ids, errors)
  if (length(others) > 0) {
    cli::cli_abort(
      c(
        "{.arg {names(settings)}} can be set only on error nodes, not on {.val {others}}.",
        i = "Variables are moved with {.fn place} or {.fn nudge}; the side of a variance is set by choosing the variance (e.g., {.val {paste(others[1], \"~~\", others[1])}})."
      ),
      call = call
    )
  }
  n <- length(ids)
  vars <- substring(ids, 3)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} error nodes chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  if (!is.null(settings$sep)) {
    sep <- settings$sep
    if (!is.numeric(sep) || anyNA(sep) || any(!is.finite(sep)) || any(sep < 0)) {
      cli::cli_abort(
        "{.arg sep} must be numbers of at least 0, not {.obj_type_friendly {sep}}.",
        call = call
      )
    }
    x@error_sep[vars] <- rep_len(sep, n)
    x@error_spacing[vars] <- NA_real_
  }
  if (!is.null(settings$spacing)) {
    if (!is.null(settings$sep)) {
      cli::cli_abort(
        "Give {.arg sep} (between edges) or {.arg spacing} (between centers), not both.",
        call = call
      )
    }
    spacing <- settings$spacing
    if (!is.numeric(spacing) || anyNA(spacing) || any(!is.finite(spacing)) || any(spacing < 0)) {
      cli::cli_abort(
        "{.arg spacing} must be numbers of at least 0, not {.obj_type_friendly {spacing}}.",
        call = call
      )
    }
    x@error_spacing[vars] <- rep_len(spacing, n)
  }
  if ("where" %in% names(settings)) {
    where <- settings$where
    # NA returns a node to the outer side
    reset <- if (S7::S7_inherits(where, ob_angle)) {
      rep(FALSE, n)
    } else {
      rep_len(is.na(where), n)
    }
    deg <- rep(NA_real_, n)
    if (any(!reset)) {
      given <- if (S7::S7_inherits(where, ob_angle)) where else where[!is.na(where)]
      deg_given <- tryCatch(
        degree(given)@degree,
        error = function(e) {
          cli::cli_abort(
            "{.arg where} must be angles, numbers (degrees), or named directions (e.g., {.val below}).",
            parent = e,
            call = call
          )
        }
      )
      deg[!reset] <- rep_len(deg_given, sum(!reset))
    }
    for (i in seq_len(n)) {
      x@error_where[[vars[i]]] <- if (reset[i]) NULL else deg[i]
    }
  }
  for (v in vars) {
    x@errors[paste0("e_", v)] <- path_place_error(x, v)
  }
  x@error_labels <- path_error_labels(x)
  attached <- names(x@recipes)[vapply(
    x@recipes,
    \(r) any(r$vars %in% vars),
    logical(1)
  )]
  if (length(attached) > 0) {
    x <- path_rebuild(x, attached)
  }
  x
}

#' Set properties of nodes chosen with restyle()
#'
#' Settings are set on the nodes as `@` would set them, so they must be
#' properties of the nodes. A setting with one value per chosen node gives
#' each its own, in the order they were chosen. Settings that are not style
#' properties (e.g., `radius`, `a`, `b`) can move the edges of the nodes, so
#' the connectors attached to them are redrawn.
#' @keywords internal
#' @noRd
path_restyle_nodes <- function(x, ids, settings, call = rlang::caller_env()) {
  if (length(settings) == 0) {
    return(x)
  }
  moving <- intersect(names(settings), c("center", "x", "y"))
  if (length(moving) > 0) {
    cli::cli_abort(
      c(
        "Variables are moved with {.fn place}, not {.fn restyle}.",
        i = "{.fn restyle} was given {.arg {moving}} for {.val {ids}}."
      ),
      call = call
    )
  }
  placing <- intersect(names(settings), c("where", "sep", "spacing"))
  if (length(placing) > 0) {
    x <- path_restyle_error_place(x, ids, settings[placing], call = call)
    settings <- settings[setdiff(names(settings), placing)]
    if (length(settings) == 0) {
      return(x)
    }
  }
  n <- length(ids)
  for (nm in names(settings)) {
    v <- settings[[nm]]
    if (!is.null(v) && !rlang::is_formula(v) && !(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {nm}} must have length 1 or one value for each of the {n} variables chosen.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  if (is_label_text(settings$label)) {
    x <- path_relabel(x, paste0(path_label_mark, ids), settings$label, call = call)
    settings$label <- NULL
    if (length(settings) == 0) {
      return(x)
    }
  }
  parts <- path_node_ids(x)
  for (part in names(parts)) {
    k <- which(ids %in% parts[[part]])
    if (length(k) == 0) {
      next
    }
    obj <- S7::prop(x, part)[ids[k]]
    for (nm in names(settings)) {
      if (!(nm %in% S7::prop_names(obj))) {
        cli::cli_abort(
          c(
            "{.arg {nm}} cannot be set on variables.",
            i = "{.cls {class(obj)[1]}} objects, such as {.val {ids[k][1]}}, have no {.arg {nm}} property.",
            i = "To change only paths, variances, or covariances, choose them alone."
          ),
          call = call
        )
      }
      v <- settings[[nm]]
      if (each_has_own(settings[nm], n)) {
        v <- v[k]
      }
      # a plain NA (e.g., `color = NA`) takes the type of the property, as
      # constructors allow
      if (is.logical(v) && length(v) > 0 && all(is.na(v))) {
        old <- S7::prop(obj, nm)
        if (is.character(old) || is.numeric(old)) {
          v <- methods::as(v, class(old)[1])
        }
      }
      obj <- tryCatch(
        {
          if (nm == "label" && !S7::S7_inherits(v, ob_label)) {
            # text replaces the text of the label, keeping its style
            if (S7::S7_inherits(obj@label, ob_label)) {
              obj@label@label <- as.character(v)
            } else {
              obj@label <- ob_label(as.character(v), center = obj@center)
            }
          } else {
            S7::prop(obj, nm) <- v
          }
          obj
        },
        error = function(e) {
          cli::cli_abort(
            "{.arg {nm}} could not be set on {.val {ids[k]}}.",
            parent = e,
            call = call
          )
        }
      )
    }
    S7::prop(x, part)[ids[k]] <- obj
  }
  # sizes and shapes move the edges of the nodes, so what is attached to
  # them is drawn again
  reshaped <- setdiff(names(settings), c(S7::prop_names(ob_style()), "label"))
  if (length(reshaped) > 0) {
    vars <- unique(sub("^(e|1)_", "", ids))
    attached <- names(x@recipes)[vapply(
      x@recipes,
      \(r) any(r$vars %in% vars),
      logical(1)
    )]
    if (length(attached) > 0) {
      x <- path_rebuild(x, attached)
    }
  }
  x
}

#' Remove parts of a path diagram
#'
#' Removes chosen paths, variances, or covariances, or only their labels,
#' from a diagram made by [ob_path_diagram()], keeping everything else, including changes made with
#' [restyle()], [place()], and [align_labels()]. Removed parts stay removed
#' when nodes are moved later. Removing a path from an error node also
#' removes the error node and its label, and so does choosing the error
#' node (e.g., `errors_of("x1")`). Removing the residual variance
#' beside an error node (e.g., `"e_x1 label"`, `"error labels"`, or
#' `variances_of(errors_of("x1"))`) keeps the error node and its path. Covariances are redrawn, so that
#' they can use a side freed by a removed variance.
#'
#' Removing a label (e.g., `"visual =~ x1 label"`, `"loading labels"`, or
#' `labels_of("loadings")`) keeps the path, variance, or covariance it was
#' on. To bring a label back, give it text with [restyle()] (e.g.,
#' `restyle(dg, "visual =~ x1", label = ".80")`). The labels of variables
#' cannot be removed with `omit()`.
#'
#' To leave parts out from the start, leave them out of the model syntax
#' or the parameter table given to [ob_path_diagram()] (e.g., with
#' `residuals = "none"` for all variances).
#' @param x a diagram made by [ob_path_diagram()] or [ob_graph()] (where
#'   removing a node removes its arrows, too)
#' @param id which parts to remove, chosen as in [restyle()]: their `id`s
#'   (e.g., `"x1 ~~ x1"` or `"visual ~~ textual"`), keywords such as
#'   `"observed variances"`, `"covariances"`, `"loading labels"`, or
#'   `"error labels"`, [path_selectors] (e.g., `covariances_of("visual")`,
#'   or `labels_of("loadings")`), or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the `id`s
#' @param group in a diagram with several groups, the names of the groups to
#'   change; `NULL` for all of them
#' @returns the diagram, without the chosen parts
#' @seealso [restyle()] to change parts instead
#' @export
#' @examples
#' model <- "
#' visual  =~ .8*x1 + .7*x2 + .6*x3
#' textual =~ .9*x4 + .8*x5
#' visual ~~ .5*textual
#' "
#' dg <- ob_path_diagram(model)
#'
#' # one covariance and one variance, by their ids
#' dg <- omit(dg, c("visual ~~ textual", "x1 ~~ x1"))
#'
#' # all variances of the latent variables
#' dg <- omit(dg, "latent variances")
#'
#' # the labels of the loadings of textual, but not their paths
#' dg <- omit(dg, labels_of(loadings_of("textual")))
#' ggdiagram(font_size = 14) + dg
omit <- function(x, id, group = NULL) {
  if (S7::S7_inherits(x, ob_graph)) {
    if (!is.null(group)) {
      cli::cli_abort("{.arg group} is only for diagrams made by {.fn ob_path_diagram}.")
    }
    return(graph_omit(x, rlang::enquo(id), call = rlang::current_env()))
  }
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram} or {.fn ob_graph}, not {.obj_type_friendly {x}}."
    )
  }
  call <- rlang::current_env()
  id <- rlang::enquo(id)
  path_in_groups(x, group = group, removes = TRUE, call = call, f = \(x) {
    path_omit(x, path_select(x, id, omitting = TRUE, call = call))
  })
}

#' Remove parts already chosen (ids as path_select() gives them)
#' @keywords internal
#' @noRd
path_omit <- function(x, chosen) {
  # residual variances beside error nodes: the labels go, the nodes stay
  is_error_label <- startsWith(chosen, path_error_label_mark)
  if (any(is_error_label)) {
    gone <- substring(chosen[is_error_label], nchar(path_error_label_mark) + 3)
    x@error_text <- x@error_text[setdiff(names(x@error_text), gone)]
    x@error_labels <- path_error_labels(x)
    chosen <- chosen[!is_error_label]
  }
  # labels of connectors: the connectors stay
  is_label <- startsWith(chosen, path_label_mark)
  if (any(is_label)) {
    labeled <- substring(chosen[is_label], nchar(path_label_mark) + 1)
    chosen <- chosen[!is_label]
    x <- path_restyle_chosen(
      x,
      setdiff(labeled, chosen),
      list(label = character(0))
    )
    if (length(chosen) == 0) {
      return(x)
    }
  }
  # what is drawn on an error node goes with it
  gone <- unlist(lapply(x@recipes[chosen], \(r) if (r$role == "error") r$vars))
  chosen <- union(chosen, names(x@recipes)[vapply(
    x@recipes,
    \(r) isTRUE(r$on_error) && any(r$vars %in% gone),
    logical(1)
  )])
  # and an arrow that ends on a path goes with it
  chosen <- union(chosen, path_moderating(x, chosen))
  removed <- x@recipes[chosen]
  # a path beside one that is removed goes back to the middle
  alone <- setdiff(unlist(lapply(removed, \(r) path_way_back(x, r))), chosen)
  # and those with bands that ended beside it are spread again
  alone <- union(alone, setdiff(path_sharing_band(x, chosen), chosen))
  x@recipes <- x@recipes[setdiff(names(x@recipes), chosen)]
  if (length(x@interval_settings) > 0) {
    x <- path_sync_intervals(x)
  }
  for (part in c("paths", "variances", "covariances")) {
    objects <- part_objects(S7::prop(x, part))
    kept <- Filter(\(o) !(o@id %in% chosen), objects)
    S7::prop(x, part) <- bind_or_null(kept)
  }
  # error nodes of removed error paths
  gone <- unlist(lapply(removed, \(r) if (r$role == "error") r$vars))
  if (length(gone) > 0) {
    errors <- part_objects(x@errors)
    x@errors <- bind_or_null(
      Filter(\(o) !(o@id %in% paste0("e_", gone)), errors)
    )
    x@error_text <- x@error_text[setdiff(names(x@error_text), gone)]
    x@error_labels <- path_error_labels(x)
  }
  # triangles of removed intercepts
  gone <- unlist(lapply(removed, \(r) if (r$role == "intercept") r$vars))
  if (length(gone) > 0) {
    x@intercepts <- bind_or_null(Filter(
      \(o) !(o@id %in% paste0("1_", gone)),
      part_objects(x@intercepts)
    ))
  }
  # covariances may have sides freed by removed variances
  covariances <- names(x@recipes)[vapply(
    x@recipes,
    \(r) r$role == "covariance",
    logical(1)
  )]
  # so may an indicator's side, by a removed loading
  loads_on <- \(r) if (r$role == "loading") r$vars[2] else NA_character_
  on <- vapply(x@recipes, loads_on, character(1))
  sharing <- names(on)[!is.na(on) & on %in% vapply(removed, loads_on, character(1))]
  alone <- union(alone, sharing)
  # and the other variances may get another width
  resized <- any(vapply(removed, \(r) r$role %in% c("variance", "covariance"), logical(1)))
  if (resized || length(c(covariances, alone)) > 0) {
    path_rebuild(x, c(covariances, alone))
  } else {
    path_slide_labels(path_realign(x))
  }
}

#' Names given by a choice evaluated as an ordinary expression (a variable,
#' or a call such as `names(cols)` or `paste0("x", 1:3)`), or `NULL` when it
#' cannot be evaluated outside a selection (e.g., `starts_with("x")`).
#' `all_of()` gives its names, as it does in a selection, and the
#' relationship selectors (e.g., `indicators_of()`) give the names and ids
#' of diagram `x`; their errors are passed on.
#' @keywords internal
#' @noRd
path_eval_names <- function(quo, x = NULL) {
  mask <- list(all_of = function(x) x)
  if (!is.null(x)) {
    mask <- c(mask, path_selector_mask(x))
  }
  value <- tryCatch(
    rlang::eval_tidy(quo, data = mask),
    error = function(e) e
  )
  if (inherits(value, "ggdiagram_selector_error")) {
    rlang::cnd_signal(value)
  }
  if (inherits(value, "error")) NULL else value
}
