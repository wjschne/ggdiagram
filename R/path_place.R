# place ----

#' Move variables in a path diagram
#'
#' @description
#' `place(x, id, from = , where = , sep = )` moves the nodes named `id` in a
#' diagram made by [ob_path_diagram()] next to `from`, as [place()] does for
#' any shape, and redraws everything attached to them: their paths,
#' variances, covariances, and error nodes. Their variances turn to point
#' away from the variables they are connected to. Settings given with
#' [restyle()] are kept.
#'
#' Give the names of the variables unnamed after the diagram, and name
#' `from` (e.g., `place(dg, "x2", from = "visual", where = "left", sep =
#' 2)`). Several variables can be moved at once, each beside its own `from`
#' (e.g., `place(dg, c("i", "s"), from = bind(c(box1, box2)), where =
#' "above")`); `from`, `where`, and `sep` can have one value for all or one
#' for each. Moving them at once is faster than one at a time, because what
#' is attached to them is drawn once, from where they all end up. Names in
#' `from` refer to where the variables are before any of them moves. So does
#' a function (or formula) of the diagram given as `from`, which lets a
#' chain of steps refer to where earlier steps put things without naming the
#' diagram in between (e.g., `from = ~ midpoint(.x@latent["F1"],
#' .x@latent["F2"])`).
#'
#' `with` carries other variables along, moved as far as the variable they
#' go with, so that a group keeps its shape (e.g., `place(dg, "eta_1", from
#' = "xi_1", where = "right", sep = 5, with = "indicators")` moves `eta_1`
#' with its indicators). `nudge(dg, x, y, id = , with = )` moves variables
#' by a distance (`x` and `y`, or an [ob_point()]); without `id`, it moves
#' them all. To put a latent variable's indicators in a row on one side of
#' it, use [arrange_indicators()].
#' @param x a diagram made by [ob_path_diagram()]
#' @param from the name of another variable in the diagram, or any shape or
#'   point to place `id` beside; or one of them for each variable moved
#'   (names in a character vector, shapes or points combined with [bind()]);
#'   or a function (or formula, as in [rlang::as_function()]) of the diagram,
#'   before the variables move, that returns one of these (e.g., `from = ~
#'   midpoint(.x@latent["F1"], .x@latent["F2"])`), so that a chain of steps
#'   can refer to where earlier steps put things
#' @param where direction from `from`: numeric (degrees), an angle, or a
#'   named direction (e.g., `"left"`, `"above"`, `"northwest"`); one for
#'   all, or one for each variable moved
#' @param sep distance between the edges of `from` and the moved node; one
#'   for all, or one for each variable moved
#' @param ... the variables to move (`id`): their names, the keywords
#'   `"latent"`, `"composites"`, and `"observed"`, or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of the names of
#'   variables (e.g., `starts_with("x")`, `c(x1, x2)`). Names given in order
#'   keep it, which matters when `from`, `where`, or `sep` has one value for
#'   each; helpers such as `starts_with()` and the keywords follow the order
#'   of the diagram.
#' @param with variables to carry along, moved as far as the variable they go
#'   with: `"indicators"` for the indicators of each latent variable (or
#'   composite) moved,
#'   the names of variables (when one is moved), or a list with the names
#'   for each variable moved. A variable that is itself moved is not
#'   carried.
#' @param object (in `nudge()`) a diagram made by [ob_path_diagram()]
#' @param y (in `nudge()`) distance up; `x` (in `nudge()`) is the distance
#'   to the right, or an [ob_point()] for both; one for all, or one for each
#'   variable in `id`
#' @param id (in `nudge()`) the variables to move, chosen as in `...` for
#'   `place()`; all of them if `NULL`
#' @returns the diagram, with the variables moved
#' @usage
#' ## S7 method for class <ob_path_diagram>
#' \special{place(x, from, where = "right", sep = 1, ..., with = NULL)}
#'
#' ## S7 method for class <ob_path_diagram>
#' \special{nudge(object, x, y, ..., id = NULL, with = NULL)}
#' @name place_path_diagram
#' @seealso [ob_path_diagram()], [restyle()], and the
#'   [Path Diagrams from lavaan Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html)
#'   article, which moves several variables at once and chooses them with a
#'   selection
#' @examples
#' model <- "
#' visual =~ .8*x1 + .7*x2 + .6*x3
#' "
#'
#' # put the indicators of visual in a column to its left: x2 first, then x1
#' # and x3 above and below it (`from` as a formula of the diagram, `.x`,
#' # refers to where the earlier step put x2)
#' dg <- ob_path_diagram(model) |>
#'   place("x2", from = "visual", where = "left", sep = 2) |>
#'   place(c("x1", "x3"), from = ~ .x@observed["x2"],
#'         where = c("above", "below"), sep = 0.1)
#' ggdiagram(font_size = 14) + dg
#'
#' # nudge() moves variables by a distance; `with = "indicators"` carries
#' # each latent variable's indicators along, e.g.,
#' # nudge(dg, y = -2, id = "visual", with = "indicators")
NULL

S7::method(
  place,
  list(ob_path_diagram, S7::class_any)
) <- function(x, from, where = "right", sep = 1, ..., with = NULL) {
  call <- rlang::caller_env()
  lay <- x@layout
  where_q <- rlang::enquo(where)
  sep_q <- rlang::enquo(sep)
  dots <- rlang::enquos(...)
  unnamed <- if (is.null(names(dots))) seq_along(dots) else which(!nzchar(names(dots)))
  # Whether an argument holds the variables to move rather than its own
  # value: a variable's bare name, a selection (which cannot be evaluated
  # outside one), or strings; strings in `where` that are all directions
  # are a direction, so that a misspelled name gets the error that lists
  # the variables.
  method_env <- environment()
  holds_ids <- function(q, directions) {
    expr <- rlang::quo_get_expr(q)
    if (rlang::is_symbol(expr) && rlang::as_string(expr) %in% lay$id) {
      return(TRUE)
    }
    v <- tryCatch(rlang::eval_tidy(q), error = function(e) e)
    if (inherits(v, "error")) {
      # A selection in `where` or `sep` cannot be evaluated outside one.
      # S7 passes the method its arguments as promises inside its call, and
      # the backtrace rlang records with an error reads that call, which
      # would evaluate the selection and replace the error. Errors from here
      # on are raised without a backtrace.
      rlang::local_options(
        "rlang:::disable_trace_capture" = TRUE,
        .frame = method_env
      )
      return(TRUE)
    }
    is.character(v) &&
      length(v) > 0 &&
      (!directions || any(v %in% lay$id) || !all(v %in% names(.namedpositions)))
  }
  # The variables to move, given unnamed, fill the first of `where` and
  # `sep` that was not named: `where` if neither was named (and then a
  # direction given unnamed fills `sep`), `sep` if `where` was.
  ids_q <- NULL
  if (length(unnamed) == 1) {
    ids_q <- dots[[unnamed]]
  } else if (length(unnamed) == 0) {
    sep_v <- tryCatch(rlang::eval_tidy(sep_q), error = function(e) e)
    if (inherits(sep_v, "error") && holds_ids(sep_q, directions = FALSE)) {
      # a selection in `sep` (`where` was named, perhaps misspelled)
      ids_q <- sep_q
      sep <- 1
    } else if (holds_ids(where_q, directions = TRUE)) {
      ids_q <- where_q
      if (is.character(sep_v)) {
        where <- sep_v
        sep <- 1
      } else {
        where <- "right"
      }
    } else if (holds_ids(sep_q, directions = FALSE)) {
      ids_q <- sep_q
      sep <- 1
    }
  }
  if (is.null(ids_q)) {
    cli::cli_abort(
      c(
        "Give the names of the variables to move, unnamed after the diagram.",
        i = "For example, {.code place(dg, \"x2\", from = \"visual\", where = \"left\")}."
      ),
      call = call
    )
  }
  ids <- path_select_vars(
    x,
    ids_q,
    subject = "The variables to move must be names of",
    call = call
  )
  n <- length(ids)
  # a function of the diagram as it is now, so that a chain of steps can
  # refer to where earlier steps put things
  if (is.function(from) || rlang::is_formula(from)) {
    from <- rlang::as_function(from, call = call)(x)
  }
  # one `from` for each variable (or one for all); names are looked up
  # where the variables are before any of them moves
  froms <- if (is.character(from)) {
    if (!(length(from) %in% c(1, n)) || !all(from %in% lay$id)) {
      cli::cli_abort(
        c(
          "{.arg from} must be the name of a variable in the diagram, or one name for each variable moved, not {.val {from}}.",
          i = "Its variables are {.val {lay$id}}."
        ),
        call = call
      )
    }
    lapply(rep_len(from, n), \(f) path_whole_node(x, f))
  } else if (n == 1) {
    list(from)
  } else {
    fl <- unbind(from)
    if (!(length(fl) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg from} must be one object, or one for each of the {n} variables moved.",
          i = "It has {length(fl)}."
        ),
        call = call
      )
    }
    rep_len(fl, n)
  }
  for (arg in c("where", "sep")) {
    v <- get(arg)
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must have length 1 or one value for each of the {n} variables moved.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  carried <- path_carried(x, ids, with, call = call)
  pick <- \(v, i) if (length(v) == 1) v else v[i]
  moved <- stats::setNames(lapply(seq_len(n), \(i) {
    place(
      path_whole_node(x, ids[i]),
      from = froms[[i]],
      where = pick(where, i),
      sep = pick(sep, i)
    )
  }), ids)
  # the variables carried along move as far as the one they go with
  for (i in seq_len(n)) {
    shift <- moved[[i]]@center - path_whole_node(x, ids[i])@center
    for (v in carried[[i]]) {
      moved[[v]] <- nudge(path_whole_node(x, v), shift)
    }
  }
  path_set_nodes(x, moved)
}

#' A variable of a path diagram, or a node of an ob_graph(), by name
#' @keywords internal
#' @noRd
path_whole_node <- function(x, v) {
  if (S7::S7_inherits(x, ob_graph)) {
    return(x@nodes[v])
  }
  S7::prop(x, path_type_part(x@layout$type[match(v, x@layout$id)]))[v]
}

#' The property that holds the nodes of each type in the layout
#' @keywords internal
#' @noRd
path_type_part <- function(type) {
  unname(c(latent = "latent", composite = "composites", observed = "observed", intercept = "intercepts")[type])
}

#' Set moved nodes, named by their variables, part by part, so that what is
#' attached to all of them is redrawn at once (path_after_move())
#' @keywords internal
#' @noRd
path_set_nodes <- function(x, moved) {
  if (S7::S7_inherits(x, ob_graph)) {
    nodes <- x@nodes
    for (v in names(moved)) {
      nodes[v] <- moved[[v]]
    }
    x@nodes <- nodes
    return(x)
  }
  if (length(x@groups) > 0) {
    # each group's own nodes move as far as those of the whole diagram
    groups <- lapply(x@groups, \(d) {
      here <- intersect(names(moved), d@layout$id)
      path_set_nodes(d, lapply(stats::setNames(here, here), \(v) {
        nudge(path_whole_node(d, v), moved[[v]]@center - path_whole_node(x, v)@center)
      }))
    })
    x@groups <- list()
    x <- path_set_nodes(x, moved)
    x@groups <- groups
    return(x)
  }
  # a chain of moves is redrawn once, at its end (path_deferred())
  if (is.null(path_defer$ids) && !isTRUE(path_riding$on) && path_can_wait(x)) {
    return(path_deferred(x, \(x) path_set_nodes(x, moved)))
  }
  lay <- x@layout
  ids <- names(moved)
  parts <- path_type_part(lay$type[match(ids, lay$id)])
  for (part in unique(parts)) {
    nodes <- S7::prop(x, part)
    for (i in which(parts == part)) {
      nodes[ids[i]] <- moved[[i]]
    }
    S7::prop(x, part) <- nodes
  }
  x
}

#' The indicators of a latent variable, in the order of the model
#' @keywords internal
#' @noRd
path_indicators <- function(x, v) {
  pt <- x@data
  unique(pt$rhs[pt$op %in% path_indicator_ops & pt$lhs == v])
}

#' Variables chosen by name, by the keywords "latent" and "observed", or by
#' a tidyselect selection among the variables of the diagram (or among its
#' latent variables only). Only variables are candidates, so node names
#' cannot clash with connector ids as they would in restyle().
#' @param quo the quosure of the choice
#' @param latent_only choose among latent variables only
#' @param subject the start of the error message for unknown names
#' @returns the names, in the order chosen
#' @keywords internal
#' @noRd
path_select_vars <- function(
    x,
    quo,
    latent_only = FALSE,
    subject = "{.arg id} must name",
    call = rlang::caller_env()) {
  x <- path_unread(x)
  lay <- x@layout
  is_graph <- S7::S7_inherits(x, ob_graph)
  latent <- if (!is_graph) lay$id[lay$type == "latent"]
  composites <- if (!is_graph) lay$id[lay$type == "composite"]
  keywords <- list(latent = latent, composites = composites)
  if (is_graph) {
    vars <- lay$id
    what <- "nodes"
    keywords <- list(nodes = vars)
  } else if (latent_only) {
    vars <- lay$id[lay$type %in% path_construct_types]
    what <- if (length(composites) > 0) "latent variables and composites" else "latent variables"
  } else {
    vars <- lay$id
    what <- "variables"
    keywords$observed <- lay$id[lay$type == "observed"]
  }
  expr <- rlang::quo_get_expr(quo)
  # character vectors, written out or in a variable, can hold keywords,
  # which win over variables of the same name
  value <- NULL
  if (
    is.character(expr) ||
      (rlang::is_call(expr, "c") &&
        all(vapply(as.list(expr)[-1], is.character, logical(1))))
  ) {
    value <- rlang::eval_tidy(quo)
  } else if (
    (rlang::is_symbol(expr) && !(rlang::as_string(expr) %in% vars)) ||
      rlang::is_call(expr)
  ) {
    v <- path_eval_names(quo, if (!is_graph) x)
    if (is.character(v)) {
      value <- v
    }
  }
  chosen <- if (!is.null(value)) {
    unlist(
      lapply(value, \(v) if (v %in% names(keywords)) keywords[[v]] else v),
      use.names = FALSE
    )
  } else {
    tryCatch(
      names(tidyselect::eval_select(
        quo,
        rlang::set_names(as.list(vars), vars),
        allow_rename = FALSE
      )),
      error = function(e) {
        cli::cli_abort(
          c(
            "Could not choose {what} of the diagram.",
            i = "Its {what} are {.val {vars}}; the keywords {.val {names(keywords)}} must be given as strings, outside a selection."
          ),
          parent = e,
          call = call
        )
      }
    )
  }
  if (length(chosen) == 0) {
    cli::cli_abort(
      c(
        "No {what} were chosen.",
        i = "Its {what} are {.val {vars}}; keywords are {.val {names(keywords)}}."
      ),
      call = call
    )
  }
  bad <- setdiff(chosen, vars)
  if (anyNA(chosen) || length(bad) > 0) {
    cli::cli_abort(
      c(
        paste0(subject, " {what} in the diagram, not {.val {bad}}."),
        i = "Its {what} are {.val {vars}}; keywords are {.val {names(keywords)}}."
      ),
      call = call
    )
  }
  if (anyDuplicated(chosen)) {
    cli::cli_abort(
      "Each variable can be chosen once, but {.val {unique(chosen[duplicated(chosen)])}} {?is/are} chosen more than once.",
      call = call
    )
  }
  chosen
}

#' The variables carried along with each of the moved variables `ids`
#' (`with`): `NULL` for none, `"indicators"` for each latent variable's
#' indicators, a character vector of names (one variable moved), or a list
#' with one character vector for each variable moved. A variable is carried
#' once, and not if it is moved itself.
#' @returns a list with one character vector for each of `ids`
#' @keywords internal
#' @noRd
path_carried <- function(x, ids, with, call = rlang::caller_env()) {
  n <- length(ids)
  vars <- x@layout$id
  if (is.null(with)) {
    return(rep(list(character(0)), n))
  }
  out <- if (identical(with, "indicators")) {
    lapply(ids, \(v) path_indicators(x, v))
  } else if (is.character(with) && n == 1) {
    list(with)
  } else if (is.list(with) && length(with) == n && all(vapply(with, \(w) is.null(w) || is.character(w), logical(1)))) {
    lapply(with, \(w) w %||% character(0))
  } else {
    cli::cli_abort(
      c(
        "{.arg with} must be {.val indicators}, the names of variables to carry along, or a list with the names for each of the {n} variables moved.",
        i = "It is {.obj_type_friendly {with}}."
      ),
      call = call
    )
  }
  bad <- setdiff(unlist(out), vars)
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "{.arg with} must name variables in the diagram, not {.val {bad}}.",
        i = "Its variables are {.val {vars}}."
      ),
      call = call
    )
  }
  seen <- ids
  for (i in seq_len(n)) {
    out[[i]] <- setdiff(unique(out[[i]]), seen)
    seen <- c(seen, out[[i]])
  }
  out
}

S7::method(nudge, list(ob_path_diagram, S7::class_numeric, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, S7::class_numeric, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, 0, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, S7::class_missing, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, 0, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_path_diagram, ob_point, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x@x, x@y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

#' Arrange the indicators of latent variables beside them
#'
#' Puts the indicators of each latent variable or composite chosen in `id` in a row (or
#' column) on one side of it, centered on it, in the order of the model,
#' and redraws what is attached to them once. A row above or below reads
#' left to right, and a column to the left or right reads top to bottom.
#' The indicators keep their sizes and angles: neighbors are `node_sep`
#' apart at their edges, and the row is `layer_sep` from the edge of the latent
#' variable, measured on the outlines of the nodes, so rotated nodes and
#' rows at any angle keep the same gaps. Rotate indicators (e.g., with
#' `restyle(dg, "observed", angle = 45)`) before arranging them.
#' An indicator of several latent variables is placed with the first.
#' @param x a diagram made by [ob_path_diagram()]
#' @param id which latent variables or composites: their names, the keywords
#'   `"latent"` and `"composites"` (both by default), or a
#'   <[`tidy-select`][dplyr::dplyr_tidy_select]> selection of their names
#'   (e.g., `starts_with("eta")`). Names given in order (e.g., `c(eta,
#'   xi)`) keep it, which matters when `where` or `layer_sep` has one value for
#'   each; helpers such as `starts_with()` and the keywords follow the order
#'   of the diagram.
#' @param where the side the indicators go on: numeric (degrees), an angle,
#'   or a named direction (e.g., `"below"`, `"right"`); one for all, or one
#'   for each latent variable
#' @param layer_sep distance between the edge of the latent variable and the
#'   nearest edges of its indicators; one for all, or one for each
#' @param node_sep distance between the edges of neighboring indicators
#' @returns the diagram, with the indicators moved
#' @seealso [place_path_diagram] to move variables, and to carry their
#'   indicators along (`with = "indicators"`)
#' @export
#' @examples
#' m <- "
#' xi =~ x1 + x2
#' eta =~ y1 + y2
#' eta ~ xi
#' "
#' dg <- ob_path_diagram(m, direction = "right")
#' arrange_indicators(dg, c("xi", "eta"), where = c("left", "right"))
#'
#' \donttest{
#' # move eta to the right of xi, then put the indicators below and above
#' dg |>
#'   place("eta", from = "xi", where = "right", sep = 4) |>
#'   arrange_indicators(c("xi", "eta"), where = c("below", "above"))
#' }
arrange_indicators <- function(x, id = c("latent", "composites"), where = "below", layer_sep = 2, node_sep = 0.25) {
  call <- rlang::current_env()
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  lay <- x@layout
  id <- path_select_vars(x, rlang::enquo(id), latent_only = TRUE, call = call)
  n <- length(id)
  for (arg in c("where", "layer_sep")) {
    v <- get(arg)
    if (!(length(v) %in% c(1, n))) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must have length 1 or one value for each of the {n} latent variables.",
          i = "It has length {length(v)}."
        ),
        call = call
      )
    }
  }
  if (!is.numeric(layer_sep) || anyNA(layer_sep) || !is.numeric(node_sep) || length(node_sep) != 1 || is.na(node_sep)) {
    cli::cli_abort(
      "{.arg layer_sep} and {.arg node_sep} must be numbers.",
      call = call
    )
  }
  where <- if (S7::S7_inherits(where, ob_angle)) {
    rep_len(where@degree, n)
  } else {
    rep_len(vapply(as.list(where), \(w) degree(w)@degree, numeric(1)), n)
  }
  layer_sep <- rep_len(layer_sep, n)
  node_of <- \(v) {
    S7::prop(x, path_type_part(lay$type[lay$id == v]))[v]
  }
  placed <- character(0)
  moved <- list()
  for (i in seq_len(n)) {
    ind <- setdiff(path_indicators(x, id[i]), c(placed, id))
    if (length(ind) == 0) {
      next
    }
    placed <- c(placed, ind)
    th <- where[i] * pi / 180
    out <- c(cos(th), sin(th))
    # along the row: of the two directions at right angles, the one that
    # points more to the right, or else down
    cands <- list(c(cos(th - pi / 2), sin(th - pi / 2)), c(cos(th + pi / 2), sin(th + pi / 2)))
    k <- if (abs(cands[[1]][1] - cands[[2]][1]) > 1e-9) {
      which.max(c(cands[[1]][1], cands[[2]][1]))
    } else {
      which.min(c(cands[[1]][2], cands[[2]][2]))
    }
    along <- cands[[k]]
    nodes <- lapply(ind, node_of)
    # the width of each node along a direction, from its outline, so that
    # rotated nodes and rows at any angle are spaced by their true edges
    extent <- \(o, d) {
      pg <- tryCatch(o@polygon, error = \(e) NULL)
      if (is.null(pg) || nrow(pg) == 0) {
        bb <- o@bounding_box
        return(abs(bb@width * d[1]) + abs(bb@height * d[2]))
      }
      diff(range(pg$x * d[1] + pg$y * d[2]))
    }
    wide <- vapply(nodes, extent, numeric(1), d = along)
    deep <- vapply(nodes, extent, numeric(1), d = out)
    lv <- node_of(id[i])
    center <- c(lv@center@x, lv@center@y)
    edge <- lv@point_at(degree(where[i]))
    reach <- sqrt(sum((c(edge@x, edge@y) - center)^2))
    offsets <- cumsum(c(0, (wide[-1] + wide[-length(wide)]) / 2 + node_sep))
    offsets <- offsets - mean(range(offsets))
    for (j in seq_along(ind)) {
      p <- center + out * (reach + layer_sep[i] + deep[j] / 2) + along * offsets[j]
      moved[[ind[j]]] <- nudge(nodes[[j]], p[1] - nodes[[j]]@center@x, p[2] - nodes[[j]]@center@y)
    }
  }
  if (length(moved) == 0) {
    return(x)
  }
  path_set_nodes(x, moved)
}

#' Move variables of a diagram by a distance
#' @keywords internal
#' @noRd
path_nudge <- function(x, dx, dy, id, with, call) {
  id <- if (rlang::quo_is_null(id)) {
    x@layout$id
  } else {
    path_select_vars(x, id, call = call)
  }
  n <- length(id)
  if (!(length(dx) %in% c(1, n)) || !(length(dy) %in% c(1, n))) {
    cli::cli_abort(
      "{.arg x} and {.arg y} must have length 1 or one value for each of the {n} variables moved.",
      call = call
    )
  }
  dx <- rep_len(dx, n)
  dy <- rep_len(dy, n)
  carried <- path_carried(x, id, with, call = call)
  moved <- list()
  for (i in seq_len(n)) {
    for (v in c(id[i], carried[[i]])) {
      moved[[v]] <- nudge(path_whole_node(x, v), dx[i], dy[i])
    }
  }
  path_set_nodes(x, moved)
}

#' After nodes have moved: record their positions, turn their variances
#' (or error nodes) away from the variables they are connected to, move
#' their error nodes and labels, and redraw their connectors. Nodes moved
#' together are all recorded first, so that each is redrawn once, from
#' where all of them are.
#' @param ids the ids of the nodes that moved
#' @keywords internal
#' @noRd
path_after_move <- function(x, ids) {
  x <- path_free_riders(x, ids)
  lay <- x@layout
  bends_before <- path_bends(x)
  node_of <- \(id) {
    S7::prop(x, path_type_part(lay$type[lay$id == id]))[id]
  }
  moved <- stats::setNames(lapply(ids, node_of), ids)
  k <- match(ids, lay$id)
  x@layout$x[k] <- vapply(moved, \(o) o@center@x, numeric(1))
  x@layout$y[k] <- vapply(moved, \(o) o@center@y, numeric(1))
  # moved nodes are no longer in a layer
  x@layout$rank[k] <- NA_integer_
  x@layout$order[k] <- NA_integer_

  errors_moved <- FALSE
  for (id in ids) {
    # its variance (or error node) points away from the variables it is
    # connected to by paths, to the nearest side
    linked <- unique(unlist(lapply(x@recipes, \(r) {
      if (r$role %in% c("loading", "regression") && id %in% r$vars) {
        setdiff(r$vars, id)
      }
    })))
    # (the variance of a random effect stays on its side)
    on_error <- isTRUE(x@recipes[[paste(id, "~~", id)]]$on_error)
    # (and that of a part of a score, clear of the arrow to the score)
    is_part <- any(vapply(x@recipes, \(r) r$role == "part" && id %in% r$vars, logical(1))) ||
      any(vapply(x@levels, \(l) !is.null(l$inner) && id %in% l$slopes, logical(1)))
    if (length(linked) > 0 && !on_error && !is_part) {
      others <- x@layout[x@layout$id %in% linked, ]
      angle <- atan2(
        moved[[id]]@center@y - mean(others$y),
        moved[[id]]@center@x - mean(others$x)
      ) * 180 / pi
      x@outward[[id]] <- (round(angle / 90) * 90) %% 360
    }

    # move its error node, if it has one
    eid <- paste0("e_", id)
    if (!is.null(x@errors) && eid %in% x@errors@id) {
      x@errors[eid] <- path_place_error(x, id, from = moved[[id]])
      errors_moved <- TRUE
    }
  }
  if (errors_moved) {
    x@error_labels <- path_error_labels(x)
  }

  touched <- names(x@recipes)[vapply(
    x@recipes,
    \(r) any(ids %in% r$vars) || r$role == "moderation",
    logical(1)
  )]
  # paths elsewhere that bent around the node where it was, or now would
  # cross it where it is
  bends_after <- path_bends(x)
  rebent <- names(bends_after)[!vapply(
    names(bends_after),
    \(n) identical(bends_before[[n]], bends_after[[n]]),
    logical(1)
  )]
  x <- path_rebuild(x, union(touched, rebent))
  if (isTRUE(path_riding$on)) {
    return(x)
  }
  path_spread_moderator_labels(x)
}

#' The computed `arc_bend` of each loading and regression (`NULL` for a
#' straight path), from the layout: what path_geometry() would give
#' @keywords internal
#' @noRd
path_bends <- function(x) {
  keep <- vapply(
    x@recipes,
    \(r) r$role %in% c("loading", "regression") && !isTRUE(r$straight),
    logical(1)
  )
  reach <- path_reaches(x)
  lapply(x@recipes[keep], \(r) path_bend(x, r, reach = reach))
}

#' How far each variable of the layout reaches from its center: the larger
#' of its extents to the right (0 degrees) and up (90 degrees). Measured for
#' all the variables at once, because making each node again (path_node())
#' for each path that might cross it is slow.
#' @param extra ids of nodes that are not in the layout yet
#' @keywords internal
#' @noRd
path_reaches <- function(x, extra = character(0)) {
  ids <- c(x@layout$id, extra)
  out <- stats::setNames(rep(NA_real_, length(ids)), ids)
  half <- list()
  for (part in c("latent", "composites", "observed")) {
    nodes <- S7::prop(x, part)
    if (is.null(nodes) || length(nodes@id) == 0) {
      next
    }
    r0 <- (nodes@point_at(degree(0)) - nodes@center)@r
    r90 <- (nodes@point_at(degree(90)) - nodes@center)@r
    out[nodes@id] <- pmax(r0, r90)
    half[[part]] <- data.frame(id = nodes@id, w = r0, h = r90)
  }
  # half the width and height of each, for path_clear_bend()
  attr(out, "half") <- do.call(rbind, unname(half))
  out
}
