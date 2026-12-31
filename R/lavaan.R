# lavaan models ----

#' A lavaan parameter table from a fit, model syntax, or a parameter table
#'
#' A fit gives its estimates, with standardized ones (`std.all`) when lavaan
#' can compute them (a fit without data cannot). Syntax gives a table
#' without estimates.
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param arg the argument name, for errors
#' @param call the function the user called, for errors
#' @returns a data.frame with at least `lhs`, `op`, and `rhs`
#' @keywords internal
#' @noRd
as_partable <- function(
  model,
  arg = rlang::caller_arg(model),
  call = rlang::caller_env()
) {
  if (is.character(model)) {
    model <- lavaan::lavaanify(model)
  } else if (inherits(model, "lavaan")) {
    model <- tryCatch(
      lavaan::parameterEstimates(model, standardized = TRUE),
      error = function(e) lavaan::parametertable(model)
    )
  }
  if (!is.data.frame(model) || !all(c("op", "lhs", "rhs") %in% colnames(model))) {
    cli::cli_abort(
      "{.arg {arg}} must be a lavaan fit object, a lavaan parameter table, or a character string with lavaan model syntax.",
      call = call
    )
  }
  model
}

# Depth of variables in lavaan models ----

#' Function to calculate hierarchy depth in lavaan models
#'
#' @param x character vector of variables in a lavaan model
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param depth initial depth
#' @param max_depth max depth at which to stop (prevents infinite loops for non-recursive models)
#'
#' @returns integer
#' @export
#'
#' @examples
#' model <- "X =~ X1 + X2"
#' get_depth("X", model = model)
#' get_depth("X1", model = model)
get_depth <- function(x, model, depth = 0L, max_depth = 20) {
  model <- as_partable(model)

  # vapply() rather than purrr::map_int(), which would wrap errors from
  # get_depth_helper() in an "In index" error
  call <- rlang::current_env()
  depths <- vapply(
    x,
    \(xx) {
      as.integer(get_depth_helper(
        xx,
        model = model,
        depth = depth,
        max_depth = max_depth,
        call = call
      ))
    },
    integer(1),
    USE.NAMES = FALSE
  )
  names(depths) <- names(x)
  depths
}

#' Function to calculate hierarchy depth in lavaan models
#'
#' Helps with get_depth
#' @param x character vector of variables in a lavaan model
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param depth initial depth
#' @param max_depth max depth at which to stop (prevents infinite loops for non-recursive models)
#' @keywords internal
#' @noRd
get_depth_helper <- function(
  x,
  model,
  depth = 0L,
  max_depth = 20,
  call = rlang::caller_env()
) {
  # Does it have children?
  children <- model |>
    dplyr::filter(.data$op %in% path_indicator_ops, .data$lhs %in% x) |>
    dplyr::pull(.data$rhs) |>
    unique()

  # Detect infinite loops
  if (depth >= max_depth) {
    cli::cli_abort(
      c(
        "Reached the maximum depth ({max_depth}) of the model hierarchy.",
        i = "The model may be nonrecursive. Increase {.arg max_depth} if it is not."
      ),
      call = call
    )
  }

  # Do children have children?
  if (length(children) > 0) {
    get_depth_helper(
      children,
      model,
      depth = depth + 1,
      max_depth = max_depth,
      call = call
    )
  } else {
    # No children, return depth
    return(depth + 1)
  }
}
