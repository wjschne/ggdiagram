# How path diagrams draw residuals ----

#' The way a path diagram draws residuals, made by residual_style()
#' @keywords internal
#' @noRd
class_residual_style <- S7::new_class(
  name = "class_residual_style",
  package = "ggdiagram",
  properties = list(
    # NA for a setting that depends on the estimates (path_settle_style())
    draw = S7::class_character,
    name = S7::class_any,
    value = S7::class_character,
    value_at = S7::class_character,
    show_ones = S7::class_logical,
    outcomes_only = S7::class_logical,
    exogenous = S7::class_character,
    covariances = S7::class_character
  )
)

# What each style sets. `value` and `value_at` that are not set follow from
# the others.
residual_styles <- local({
  base <- list(
    draw = "variance",
    name = "none",
    value = "variance",
    show_ones = FALSE,
    outcomes_only = FALSE,
    exogenous = "variance",
    covariances = "variables"
  )
  with <- function(...) utils::modifyList(base, list(...))
  list(
    variance = base,
    error = with(draw = "error", covariances = "errors"),
    arrow = with(draw = "arrow", covariances = "errors"),
    none = with(draw = "none", value = "none", exogenous = "none"),
    ram = base,
    lisrel = with(draw = "arrow", name = "greek", value = "none", covariances = "errors"),
    amos = with(
      draw = "error",
      name = "e",
      value = NA_character_,
      show_ones = NA,
      exogenous = NA_character_,
      covariances = "errors"
    )
  )
})

#' How a path diagram draws residuals
#'
#' Path diagrams differ in how they show residuals, their variances, and the
#' numbers that go with them. `residual_style()` starts from a `style` and
#' changes parts of it, for the `residuals` argument of [ob_path_diagram()]:
#' `ob_path_diagram(fit, residuals = residual_style("lisrel", value =
#' "variance"))`. A style as it is can be given by its name:
#' `ob_path_diagram(fit, residuals = "lisrel")`.
#'
#' The styles are:
#'
#' * `"variance"` (or `"ram"`): a double-headed arrow from each variable to
#'   itself, labeled with its variance or residual variance, as in the
#'   reticular action model (RAM).
#' * `"error"`: an error node with a path to its variable, and the residual
#'   variance just beyond it.
#' * `"arrow"`: a short arrow from the residual variance to the variable.
#' * `"lisrel"`: a short arrow from the Greek letter of the residual, with no
#'   number: \eqn{\delta} for indicators of factors that have no predictors,
#'   \eqn{\epsilon} for indicators of factors that do, and \eqn{\zeta} for
#'   outcomes.
#' * `"amos"`: error nodes named *e*~1~, *e*~2~, and so on. With
#'   unstandardized estimates (`estimates = "est"`), each error path shows
#'   its `1`, each error has its variance, and the variances of the other
#'   variables are at their upper right corners. With standardized estimates,
#'   the R-squared of each variable that has predictors is at its corner, and
#'   there are no variances.
#' * `"none"`: no residuals or variances.
#'
#' The named notations follow common practice rather than one source, and
#' authors differ in the details.
#' @param style the style to start from
#' @param name the name of each residual, at the start of its arrow or in its
#'   error node: `"none"`, `"e"` (*e*~1~, *e*~2~, ...), `"ed"` (`E1`, `E2`,
#'   ... for observed variables and `D1`, `D2`, ... for latent ones, as in
#'   EQS), `"greek"` (as in the `"lisrel"` style), or a function (or a
#'   formula, as in [rlang::as_function()]) that is given the names of the
#'   variables and returns those of their residuals (e.g., `~ paste0("u_",
#'   .x)`)
#' @param value the number for each residual: `"variance"` (standardized or
#'   not, as the diagram's other estimates are), `"coefficient"` (the path
#'   from an error with a variance of 1, which is the square root of the
#'   standardized residual variance, as in Wright's path analysis), `"r2"`
#'   (the proportion of variance explained), or `"none"`. All but the first
#'   and last need a model with standardized estimates.
#' @param value_at where the number goes: `"beside"` the error (or the
#'   double-headed arrow), `"inside"` the error node (or at the start of the
#'   short arrow) in place of a name, on a `"loop"` (a double-headed arrow) on
#'   the error node, on the error's `"path"`, or at the upper right `"corner"`
#'   of the variable. By default, an R-squared is at the corner, a coefficient
#'   is on the path, and a variance is beside the error, or at the start of a
#'   short arrow without a name.
#' @param show_ones if `TRUE`, the path of each error is labeled `1`, the
#'   value it is fixed to
#' @param outcomes_only if `TRUE`, only variables with regressions have
#'   residuals, not indicators
#' @param exogenous how the variances of variables without predictors are
#'   shown: `"variance"` (a double-headed arrow), `"corner"` (the number at
#'   the upper right corner), or `"none"` (or `FALSE`)
#' @param covariances whether residual covariances join the `"errors"` or their
#'   `"variables"`
#' @returns a style, for the `residuals` of [ob_path_diagram()]
#' @seealso [ob_path_diagram()], and [restyle()] and [omit()] to change or
#'   leave out the residuals of some variables
#' @export
#' @examples
#' model <- "visual =~ .8*x1 + .7*x2 + .6*x3"
#' ob_path_diagram(model, residuals = "lisrel")@errors@label@label
#'
#' # short arrows from E1, E2, and E3, with coefficients on them
#' wright <- residual_style("arrow", name = "ed", value = "coefficient")
#' ggdiagram(font_size = 12) + ob_path_diagram(model, residuals = wright)
residual_style <- function(
  style = c("variance", "error", "arrow", "none", "ram", "lisrel", "amos"),
  name = NULL,
  value = NULL,
  value_at = NULL,
  show_ones = NULL,
  outcomes_only = NULL,
  exogenous = NULL,
  covariances = NULL
) {
  style <- false_to_none(style, "style", names(residual_styles))
  style <- rlang::arg_match(style)
  set <- residual_styles[[style]]
  if (!is.null(name)) {
    if (is.function(name) || rlang::is_formula(name)) {
      set$name <- rlang::as_function(name)
    } else {
      names_known <- c("none", "e", "ed", "greek")
      name <- false_to_none(name, "name", names_known)
      set$name <- rlang::arg_match(name, names_known)
    }
  }
  if (!is.null(value)) {
    value <- false_to_none(value, "value", c("variance", "coefficient", "r2", "none"))
    set$value <- rlang::arg_match(value, c("variance", "coefficient", "r2", "none"))
  }
  if (!is.null(value_at)) {
    set$value_at <- rlang::arg_match(value_at, c("beside", "inside", "loop", "path", "corner"))
  }
  if (!is.null(exogenous)) {
    exogenous <- false_to_none(exogenous, "exogenous", c("variance", "corner", "none"))
    set$exogenous <- rlang::arg_match(exogenous, c("variance", "corner", "none"))
  }
  if (!is.null(covariances)) {
    set$covariances <- rlang::arg_match(covariances, c("errors", "variables"))
  }
  for (arg in c("show_ones", "outcomes_only")) {
    v <- get(arg)
    if (is.null(v)) {
      next
    }
    if (!rlang::is_bool(v)) {
      cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {v}}.")
    }
    set[[arg]] <- v
  }
  set$value_at <- set$value_at %||% residual_value_at(set)
  residual_check(set)
  rlang::inject(class_residual_style(!!!set))
}

#' Where a residual's number goes when it is not said
#' @keywords internal
#' @noRd
residual_value_at <- function(set) {
  if (is.na(set$value)) {
    # settled with the estimates
    NA_character_
  } else if (set$draw == "none" || set$value %in% "r2") {
    "corner"
  } else if (set$value %in% "coefficient") {
    "path"
  } else if (set$draw == "arrow" && identical(set$name, "none")) {
    "inside"
  } else {
    "beside"
  }
}

#' Stop for settings that do not go together
#' @keywords internal
#' @noRd
residual_check <- function(set, call = rlang::caller_env()) {
  named <- !identical(set$name, "none")
  has_errors <- set$draw %in% c("error", "arrow")
  shown <- !(set$value %in% "none")
  if (!has_errors) {
    needs <- c(
      name = named,
      value = set$value %in% "coefficient",
      value_at = shown && !(set$value_at %in% c("corner", if (set$draw == "variance") "beside")),
      show_ones = isTRUE(set$show_ones)
    )
    if (any(needs)) {
      bad <- names(needs)[needs]
      cli::cli_abort(
        c(
          "{cli::qty(bad)}{.arg {bad}} {?needs/need} residuals with paths of their own.",
          i = "Start from a {.arg style} such as {.val error}, {.val arrow}, or {.val lisrel}."
        ),
        call = call
      )
    }
  }
  if (shown && set$value_at %in% "inside" && named) {
    cli::cli_abort(
      c(
        "A residual's name and its number cannot both be inside.",
        i = "Use another {.arg value_at}, or {.code name = \"none\"}."
      ),
      call = call
    )
  }
  if (shown && set$value_at %in% "path" && isTRUE(set$show_ones)) {
    cli::cli_abort(
      "The path of an error cannot show both its number and a 1 ({.code show_ones = TRUE}).",
      call = call
    )
  }
  invisible(set)
}

#' The style given as the `residuals` of ob_path_diagram()
#' @keywords internal
#' @noRd
path_residual_style <- function(residuals, call = rlang::caller_env()) {
  if (S7::S7_inherits(residuals, class_residual_style)) {
    return(residuals)
  }
  residuals <- false_to_none(residuals, "residuals", names(residual_styles), call = call)
  residuals <- rlang::arg_match(residuals, names(residual_styles), error_call = call)
  residual_style(residuals)
}

#' Settle the settings of a style that depend on the estimates shown
#' @param kind `"est"`, `"none"`, or a kind of standardized estimates
#' @keywords internal
#' @noRd
path_settle_style <- function(style, kind) {
  if (!anyNA(c(style@value, style@value_at, style@show_ones, style@exogenous))) {
    return(style)
  }
  standardized <- !(kind %in% c("est", "none"))
  if (is.na(style@value)) {
    style@value <- if (standardized) "r2" else if (kind == "est") "variance" else "none"
  }
  if (is.na(style@value_at)) {
    style@value_at <- residual_value_at(
      list(draw = style@draw, name = style@name, value = style@value)
    )
  }
  if (is.na(style@show_ones)) {
    style@show_ones <- !standardized && !(style@value != "none" && style@value_at == "path")
  }
  if (is.na(style@exogenous)) {
    style@exogenous <- if (kind == "est") "corner" else "none"
  }
  style
}

#' The names of residuals
#' @param v the variables that have them, in the order of the diagram
#' @param pt the parameter table
#' @keywords internal
#' @noRd
path_residual_names <- function(v, pt, name, call = rlang::caller_env()) {
  if (is.function(name)) {
    out <- name(v)
    if (!is.character(out) || length(out) != length(v)) {
      cli::cli_abort(
        "The function given as {.arg name} must return one name for each of the {length(v)} variables, not {.obj_type_friendly {out}}.",
        call = call
      )
    }
    out[is.na(out)] <- ""
    return(out)
  }
  is_loading <- pt$op == "=~"
  outcomes <- pt$lhs[pt$op == "~"]
  latent <- v %in% pt$lhs[pt$op %in% path_indicator_ops]
  count <- \(g) stats::ave(seq_along(v), g, FUN = seq_along)
  if (name == "e") {
    return(paste0("*e*~", seq_along(v), "~"))
  }
  if (name == "ed") {
    return(paste0(ifelse(latent, "D", "E"), count(latent)))
  }
  if (name == "greek") {
    # indicators of a factor that has predictors are LISREL's y variables
    factor_of <- pt$lhs[is_loading][match(v, pt$rhs[is_loading])]
    inner <- c(outcomes, pt$rhs[is_loading & pt$rhs %in% pt$lhs[is_loading]])
    letter <- ifelse(
      v %in% inner,
      "\u03b6",
      ifelse(factor_of %in% inner, "\u03b5", "\u03b4")
    )
    return(paste0("*", letter, "*~", count(letter), "~"))
  }
  rep("", length(v))
}

#' The numbers of residuals
#' @param self the rows of the parameter table that are variances
#' @param text their labels, as the other estimates are shown
#' @keywords internal
#' @noRd
path_residual_values <- function(self, text, value, path_text, call = rlang::caller_env()) {
  if (value == "none") {
    return(rep("", nrow(self)))
  }
  if (value == "variance") {
    return(text)
  }
  if (!("std.all" %in% names(self))) {
    cli::cli_abort(
      c(
        "{.arg model} has no standardized estimates, which {.code value = {.val {value}}} needs.",
        i = "Give a fitted model, or choose another {.arg value} in {.fn residual_style}."
      ),
      call = call
    )
  }
  std <- self$std.all
  # (a residual variance below 0 has no square root)
  x <- if (value == "r2") 1 - std else sqrt(ifelse(std < 0, NA, std))
  out <- round_probability(round(x, 10), round_zero_one = TRUE)
  out[is.na(x)] <- ""
  path_text(out)
}

#' Does a covariance of a diagram join the errors of its variables?
#' @keywords internal
#' @noRd
path_joins_errors <- function(x, r) {
  if (r$role != "covariance") {
    return(FALSE)
  }
  if (isTRUE(r$on_error)) {
    return(TRUE)
  }
  identical(x@residual_covariances, "errors") &&
    all(paste0("e_", r$vars, " -> ", r$vars) %in% names(x@recipes))
}

#' The numbers at the upper right corners of variables: inside the corner of
#' a box, so that they are clear of arrows, and outside a circle
#'
#' Those drawn before keep their style, as with path_error_labels().
#' @keywords internal
#' @noRd
path_corner_labels <- function(x) {
  txt <- x@corner_text[nzchar(x@corner_text)]
  txt <- txt[names(txt) %in% x@layout$id]
  if (length(txt) == 0) {
    return(NULL)
  }
  old <- x@corner_labels
  bind_or_null(purrr::map2(names(txt), unname(txt), \(v, lb) {
    is_box <- !(x@layout$type[match(v, x@layout$id)] %in% path_construct_types)
    node <- path_node(x, v)
    # a circle's number goes to a corner that no line ends at
    side <- if (is_box) 45 else path_free_corner(x, node)
    p <- node@point_at(degree(side))
    center <- ob_point(p@x, p@y)
    if (!is.null(old) && v %in% old@id) {
      kept <- old[v]
      kept@label <- lb
      kept@center <- center
      if (!is_box && kept@hjust %in% 0:1) {
        kept@hjust <- as.numeric(abs(side) > 90)
        kept@vjust <- as.numeric(side < 0)
      }
      return(kept)
    }
    ob_label(
      lb,
      center = center,
      hjust = as.numeric(is_box || abs(side) > 90),
      vjust = as.numeric(is_box || side < 0),
      fill = NA,
      size = 10,
      id = v
    )
  }))
}

#' The corner of a node (degrees) that is furthest from the ends of the
#' lines attached to it: the upper right one, if no line ends near it
#' @keywords internal
#' @noRd
path_free_corner <- function(x, node) {
  cx <- node@center@x
  cy <- node@center@y
  reach <- (node@point_at(degree(45)) - node@center)@r
  ends <- unlist(lapply(c("paths", "variances", "covariances"), \(part) {
    lapply(part_objects(S7::prop(x, part)), \(o) {
      if (S7::S7_inherits(o, ob_segment)) {
        d <- cbind(c(o@p1@x, o@p2@x) - cx, c(o@p1@y, o@p2@y) - cy)
        near <- sqrt(rowSums(d^2)) < 1.1 * reach
        return(atan2(d[near, 2], d[near, 1]) * 180 / pi)
      }
      p <- if (S7::prop_exists(o, "p")) o@p else NULL
      if (is.null(p) || !is.list(p)) {
        return(NULL)
      }
      lapply(p, \(q) {
        k <- c(1, q@length)
        d <- cbind(q@x[k] - cx, q@y[k] - cy)
        near <- sqrt(rowSums(d^2)) < 1.1 * reach
        atan2(d[near, 2], d[near, 1]) * 180 / pi
      })
    })
  }))
  corners <- c(45, 135, -45, -135)
  if (length(ends) == 0) {
    return(corners[1])
  }
  gap <- vapply(
    corners,
    \(k) min(abs(((ends - k + 180) %% 360) - 180)),
    numeric(1)
  )
  if (any(gap > 25)) corners[gap > 25][1] else corners[which.max(gap)]
}

#' The ends of a covariance of errors, in the order in which it is drawn
#'
#' The curve bulges to the left of `a` -> `b`: beyond errors that are on the
#' same side of their variables, and otherwise away from the middle.
#' `level` is whether they are on the same side.
#' @keywords internal
#' @noRd
path_error_cov_ends <- function(x, r) {
  e <- path_cov_ends(x, r)
  a <- path_node(x, paste0("e_", e$a))@center
  b <- path_node(x, paste0("e_", e$b))@center
  v <- c(b@x - a@x, b@y - a@y)
  at <- vapply(c(e$a, e$b), \(n) path_residual_side(x, n) %||% NA_real_, numeric(1))
  level <- !anyNA(at) && abs(((at[[1]] - at[[2]] + 180) %% 360) - 180) < 45
  out <- at[[1]] * pi / 180
  if (level && -v[2] * cos(out) + v[1] * sin(out) < 0) {
    e[c("a", "b")] <- e[c("b", "a")]
    v <- -v
  }
  list(a = e$a, b = e$b, v = v, level = level, skipped = e$skipped)
}

#' The nodes, angle, and looseness of a covariance of errors
#' @keywords internal
#' @noRd
path_error_covariance <- function(x, r) {
  e <- path_error_cov_ends(x, r)
  a <- path_node(x, paste0("e_", e$a))
  out <- list(x = a, y = path_node(x, paste0("e_", e$b)))
  if (path_draws_arc(x, r)) {
    return(out)
  }
  # Where the curve leaves the errors (degrees from the line between them),
  # its direction there, and how far beyond the line it goes: under what is
  # written or drawn beyond the errors, and further around those in between,
  # so that curves from the same error are nested
  labeled <- any(nzchar(x@error_text))
  looped <- any(vapply(x@recipes, \(o) o$role == "variance" && isTRUE(o$on_error), logical(1)))
  around <- e$skipped > 0
  shape <- if (!e$level) {
    c(45, 45, 0)
  } else if (looped) {
    if (around) c(10, 60, 3.1) else c(5, 70, 1.8)
  } else if (labeled) {
    if (around) c(30, 50, 2.2) else c(15, 60, 1.6)
  } else {
    if (around) c(60, 60, 1.3) else c(55, 55, 1.2)
  }
  depth <- shape[3] + 0.9 * max(e$skipped - 1, 0)
  if (around && (labeled || looped) && abs(e$v[1]) < abs(e$v[2])) {
    # numbers are wider than they are tall
    depth <- depth + 0.4
  }
  rad <- shape * pi / 180
  radius <- (a@point_at(degree(0)) - a@center)@r
  span <- max(sqrt(sum(e$v^2)) - 2 * radius * cos(rad[1]), 0.5)
  loose <- 2 * (depth - radius * sin(rad[1])) / (0.75 * sin(rad[2]) * span)
  out$theta <- shape[1]
  if (shape[2] > shape[1]) {
    out$bend <- shape[2] - shape[1]
  }
  out$looseness <- max(loose, if (around || !e$level) 1 else 0.5) *
    path_maker_looseness(x@makers[[r$maker]])
  out
}

#' Turn residuals away from the paths that go by them
#'
#' A variable alone in its layer has its residual on one of its two free
#' sides. When a path between other variables goes by on that side, and none
#' does on the other, the residual goes to the other.
#' @returns the variables whose residuals are turned, and `x@outward` changed
#' @keywords internal
#' @noRd
path_clear_sides <- function(x) {
  lay <- x@layout
  # (moderators are in no layer)
  lay <- lay[!is.na(lay$rank), ]
  alone <- lay$id[stats::ave(lay$order, lay$rank, FUN = length) == 1]
  # not those at the ends, whose residuals point away from the diagram
  alone <- alone[lay$rank[match(alone, lay$id)] %in% setdiff(lay$rank, range(lay$rank))]
  if (length(alone) == 0) {
    return(x)
  }
  reach <- path_reaches(x)
  bends <- path_bends(x)
  at <- \(v) unlist(lay[lay$id == v, c("x", "y")])
  for (v in alone) {
    out <- x@outward[[v]] * pi / 180
    out <- c(cos(out), sin(out))
    sides <- c(FALSE, FALSE)
    for (id in names(bends)) {
      vars <- x@recipes[[id]]$vars
      if (v %in% vars) {
        next
      }
      from <- at(vars[1])
      chord <- at(vars[2]) - from
      span <- sqrt(sum(chord^2))
      if (span == 0) {
        next
      }
      right <- c(chord[[2]], -chord[[1]]) / span
      along <- sum((at(v) - from) * chord) / span^2
      if (along <= 0.05 || along >= 0.95) {
        next
      }
      # where the path is when it passes the variable
      bulge <- (bends[[id]] %||% 0) * span / 2 * 4 * along * (1 - along)
      by <- from + along * chord + bulge * right - at(v)
      # (how near: the variable, and a residual with its number)
      past <- sum(by * out)
      if (abs(past) < reach[[v]] + 2.5) {
        sides[if (past > 0) 1 else 2] <- TRUE
      }
    }
    if (sides[1] && !sides[2]) {
      x@outward[[v]] <- (x@outward[[v]] + 180) %% 360
    }
  }
  x
}

# the room (between edges) that a residual that is moved should have around it
path_residual_room <- 0.5

#' Move residuals off the regression paths that they are on
#'
#' A variable with paths on every side (e.g., a latent variable between its
#' cause and its outcome, with other causes across from its indicators) has no
#' free side, so its residual would be on one of the paths. It goes to
#' the first side, or else the nearest corner, with room between the paths,
#' covariances, and nodes, or else to the place with the most. Residuals that are on no path stay, as do
#' those that would touch something everywhere, and those on loadings, so that
#' the residuals of a row of indicators stay in a row.
#' @returns `x`, with `x@outward` changed
#' @keywords internal
#' @noRd
path_residuals_off_paths <- function(x) {
  lay <- x@layout
  sides <- lapply(stats::setNames(nm = lay$id), \(v) path_residual_side(x, v))
  sides <- unlist(Filter(Negate(is.null), sides))
  is_regression <- vapply(x@recipes, \(r) identical(r$role, "regression"), logical(1))
  if (length(sides) == 0 || !any(is_regression)) {
    return(x)
  }
  o <- path_obstacles(x)
  is_path <- names(o$lines) %in% names(x@recipes)[is_regression]
  nodes <- o$discs[o$discs$part == "node", ]
  # the circles that a residual fills (`x`, `y`, and `r` in each row), on a
  # side of its variable: a loop, or an error node and points on its arrow
  fills <- function(v, angle) {
    node <- path_node(x, v)
    edge <- (node@point_at(degree(angle)) - node@center)@r
    if (is.null(x@errors) || !(paste0("e_", v) %in% x@errors@id)) {
      r <- 0.4
      out <- edge + r
    } else {
      e <- x@errors[paste0("e_", v)]
      size <- (e@point_at(degree(angle)) - e@center)@r
      spacing <- unname(x@error_spacing[v])
      out <- if (is.na(spacing)) edge + unname(x@error_sep[v]) + size else spacing
      shaft <- seq(edge, max(out - size, edge), length.out = 6)
      r <- c(size, rep(0, 6))
      out <- c(out, shaft)
    }
    cbind(
      x = node@center@x + out * cos(angle * pi / 180),
      y = node@center@y + out * sin(angle * pi / 180),
      r = r
    )
  }
  # from the edges of the circles to the nearest line, and to other circles
  to_lines <- function(d, lines) {
    min(Inf, vapply(seq_len(nrow(d)), \(i) {
      min(Inf, vapply(lines, \(l) distance_to_line(d[i, 1:2], l), numeric(1))) - d[i, 3]
    }, numeric(1)))
  }
  to_circles <- function(d, o) {
    if (NROW(o) == 0) {
      return(Inf)
    }
    min(sqrt(outer(d[, "x"], o[, "x"], "-")^2 + outer(d[, "y"], o[, "y"], "-")^2) - outer(d[, "r"], o[, "r"], "+"))
  }
  # (exact places take time to find, so not for residuals far from every path)
  about <- o$discs[o$discs$part == "residual", ]
  near <- vapply(seq_len(nrow(about)), \(i) {
    at <- c(about$x[i], about$y[i])
    any(vapply(o$lines[is_path], \(l) distance_to_line(at, l) < 2, logical(1)))
  }, logical(1))
  for (v in intersect(names(sides), about$id[near])) {
    now <- sides[[v]]
    here <- fills(v, now)
    if (to_lines(here[1, , drop = FALSE], o$lines[is_path]) > 0) {
      next
    }
    others <- as.matrix(nodes[nodes$id != v, c("x", "y", "r")])
    residuals <- do.call(rbind, lapply(setdiff(names(sides), v), \(u) fills(u, sides[[u]])))
    around <- now + c(0, 90, -90, 180, 45, -45, 135, -135)
    room <- vapply(around, \(a) {
      d <- fills(v, a)
      min(to_lines(d, o$lines), to_circles(d, others), to_circles(d, residuals))
    }, numeric(1))
    if (max(room) <= 0) {
      next
    }
    roomy <- room >= path_residual_room
    x@outward[[v]] <- around[if (any(roomy)) which(roomy)[1] else which.max(room)] %% 360
    sides[[v]] <- x@outward[[v]]
  }
  x
}

#' The distance from a point to a line through several points
#' @param p the point (`x`, `y`)
#' @param line a matrix with a point in each row
#' @keywords internal
#' @noRd
distance_to_line <- function(p, line) {
  a <- line[-nrow(line), , drop = FALSE]
  d <- line[-1, , drop = FALSE] - a
  to <- cbind(p[[1]] - a[, 1], p[[2]] - a[, 2])
  t <- pmin(1, pmax(0, rowSums(to * d) / pmax(rowSums(d^2), 1e-12)))
  min(sqrt(rowSums((to - t * d)^2)))
}
