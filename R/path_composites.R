# Composites in path diagrams ----

# A composite (`C <~ x1 + x2`) is made from its indicators, so its arrows run
# from them (PATH-1 in `dev/PRINCIPLES.md`). Except for that, it is laid out,
# chosen, and moved like a latent variable: its weights are recipes with the
# role "loading" and `made = TRUE`, with the composite first in `vars`.

#' @rdname sem_nodes
#' @export
ob_composite <- redefault(
  ob_ngon,
  n = 6,
  radius = sqrt(8 * (1 + sqrt(5)) / (6 * sqrt(3))),
  angle = 0,
  # like a circle, it has an outline also when it is filled (the option is
  # read when a node is made)
  color = quote(diagram_option("ink"))
)

# lavaan's operators between a variable and its indicators
path_indicator_ops <- c("=~", "<~")

# and all those of the lines with one arrowhead
path_directed_ops <- c(path_indicator_ops, "~")

# the types of the variables that have indicators
path_construct_types <- c("latent", "composite")

#' The type of each variable of a parameter table
#' @returns `"latent"`, `"composite"`, or `"observed"`
#' @keywords internal
#' @noRd
path_variable_types <- function(pt, vars) {
  ifelse(
    vars %in% pt$lhs[pt$op == "<~"],
    "composite",
    ifelse(vars %in% pt$lhs[pt$op == "=~"], "latent", "observed")
  )
}

#' Whether a recipe is a weight of a composite
#' @keywords internal
#' @noRd
path_is_weight <- function(r) r$role == "loading" && isTRUE(r$made)

#' The variables at the start and end of the arrow of a loading, weight,
#' or regression
#' @keywords internal
#' @noRd
path_arrow_vars <- function(r) if (path_is_weight(r)) rev(r$vars) else r$vars

#' The rows of a parameter table that composites make superfluous
#'
#' The variance of a composite without predictors follows from its indicators.
#' The variances and covariances of its observed indicators are those of the
#' data: lavaan does not estimate them, and there are so many that they hide
#' the rest. Those written in the model syntax are drawn.
#' @param pt a parameter table
#' @param covariances whether the variances and covariances of the indicators
#'   are drawn
#' @returns a logical vector
#' @keywords internal
#' @noRd
path_composite_rows <- function(pt, covariances = FALSE) {
  weights <- pt[pt$op == "<~", , drop = FALSE]
  if (nrow(weights) == 0) {
    return(rep(FALSE, nrow(pt)))
  }
  composites <- unique(weights$lhs)
  caused <- c(pt$lhs[pt$op == "~"], pt$rhs[pt$op == "=~"])
  constructs <- pt$lhs[pt$op %in% path_indicator_ops]
  parts <- setdiff(weights$rhs, constructs)
  in_syntax <- pt$user %in% 1
  own <- pt$op == "~~" & pt$lhs == pt$rhs & pt$lhs %in% setdiff(composites, caused)
  # a composite with its own indicator
  pair <- paste(pt$lhs, pt$rhs)
  whole <- pt$op == "~~" &
    pair %in% c(paste(weights$lhs, weights$rhs), paste(weights$rhs, weights$lhs))
  # (an indicator with causes has a residual, as does one of a factor)
  is_residual <- pt$lhs == pt$rhs & pt$lhs %in% caused
  of_parts <- !covariances & pt$op == "~~" & pt$lhs %in% parts & pt$rhs %in% parts &
    !is_residual
  (own | whole | of_parts) & !in_syntax
}
