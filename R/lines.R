ln_styles <- c("alpha", "color", "lineend", "linejoin", "linewidth", "linetype")
vline_aesthetics_list <- class_aesthetics_list(
  geom = ggplot2::geom_vline,
  required_aes = "xintercept",
  omit_names = c("slope", "intercept", "a", "b", "c", "group", "id"),
  mappable_bare = character(0),
  mappable_identity = c("color", "linewidth", "linetype", "alpha"),
  not_mappable = character(0),
  style = ln_styles
)

abline_aesthetics_list <- class_aesthetics_list(
  geom = ggplot2::geom_abline,
  mappable_bare = character(0),
  mappable_identity = c("color", "linewidth", "linetype", "alpha"),
  not_mappable = character(0),
  required_aes = c("intercept", "slope"),
  omit_names = c("xintercept", "a", "b", "c", "group"),
  style = ln_styles
)

abline_aesthetics <-
  ln_props <- list(
    # primary ----
    primary = list(
      # ax + by + c = 0
      a = S7::new_property(class = S7::class_numeric, default = 0),
      b = S7::new_property(class = S7::class_numeric, default = 0),
      c = S7::new_property(class = S7::class_numeric, default = 0)
    ),
    styles = ob_style@properties[ln_styles],
    # derived ----
    derived = list(
      slope = S7::new_property(
        getter = function(self) {
          -self@a / self@b
        }
      ),
      intercept = S7::new_property(
        getter = function(self) {
          -self@c / self@b
        }
      ),
      xintercept = S7::new_property(
        getter = function(self) {
          -self@c / self@a
        }
      ),
      angle = S7::new_property(
        getter = function(self) {
          degree(radian(atan(self@slope)))
        }
      ),
      length = S7::new_property(
        getter = function(self) {
          length(self@a)
        }
      ),
      style = S7::new_property(
        getter = function(self) {
          pr <- `names<-`(purrr::map(ln_styles, prop, object = self), ln_styles)
          rlang::inject(ob_style(!!!get_non_empty_list(pr)))
        },
        setter = function(self, value) {
          s <- self@style + value
          s_list <- get_non_empty_props(s)
          s_list <- s_list[names(s_list) %in% ln_styles]
          self <- rlang::inject(S7::set_props(self, !!!s_list))
          self
        }
      ),
      tibble = S7::new_property(getter = function(self) {
        d <- list(
          slope = self@slope,
          intercept = self@intercept,
          xintercept = self@xintercept,
          a = self@a,
          b = self@b,
          c = self@c,
          alpha = self@alpha,
          color = c(self@color),
          lineend = self@lineend,
          linejoin = self@linejoin,
          linewidth = self@linewidth,
          linetype = self@linetype,
          id = self@id
        )
        shape_tibble(d)
      })
    ),
    # functions ----
    funs = list(
      equation = S7::new_property(S7::class_function, getter = function(self) {
        \(
          type = c("y", "general", "parametric"),
          output = c("markdown", "latex"),
          digits = 2
        ) {
          type <- rlang::arg_match(type)
          output <- rlang::arg_match(output)
          equation(self, type = type, output = output, digits = digits)
        }
      }),
      geom = S7::new_property(S7::class_function, getter = function(self) {
        \(...) {
          as.geom(self, ...)
        }
      }),
      place = pr_place,
      point_at_x = S7::new_property(
        S7::class_function,
        getter = function(self) {
          \(x = 0, ...) {
            if (any(self@b == 0)) {
              cli::cli_abort("{.fn point_at_x} is not possible with vertical lines.")
            }
            ob_point(
              x = x,
              y = x * self@slope + self@intercept,
              style = self@style,
              ...
            )
          }
        }
      ),
      point_at_y = S7::new_property(
        S7::class_function,
        getter = function(self) {
          \(y = 0, ...) {
            if (any(self@a == 0)) {
              cli::cli_abort("{.fn point_at_y} is not possible with horizontal lines.")
            }
            ob_point(
              x = -1 * y * self@b / self@a - self@c / self@a,
              y = y,
              style = self@style,
              ...
            )
          }
        }
      ),
      projection = S7::new_property(
        S7::class_function,
        getter = function(self) {
          \(p, ...) {
            projection(p, self, ...)
          }
        }
      )
    ),
    # information ----
    info = list(
      aesthetics = S7::new_property(getter = function(self) {
        abline_aesthetics_list
      })
    )
  )


# ob_line----

#' ob_line class
#'
#' Creates a line
#'
#' @param a coefficient in general form: a * x + b * y + c = 0. Give `a`,
#'   `b`, and `c` together.
#' @param b coefficient in general form: a * x + b * y + c = 0
#' @param c constant in general form: a * x + b * y + c = 0
#' @param slope coefficient in y = slope * x + intercept. If `slope` is
#'   given without `intercept`, the line passes through the origin, or through
#'   (`xintercept`, 0) when `xintercept` is given. *Read-only after creation.*
#' @param intercept value of y when x is 0. If `intercept` is given without
#'   `slope`, the line is horizontal. *Read-only after creation.*
#' @param xintercept value of x when y is 0. Given alone, it makes a vertical
#'   line. *Read-only after creation.*
#' @inheritParams ob_style
#' @param style an [ob_style] object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the circle's aesthetic properties
#' @prop angle The angle of the line
#' @prop equation Returns a character string with the equation for the line
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggplot2::geom_line`.
#' @prop length The number of lines in the line object
#' @prop point_at_x A function that finds the point on each line where x is equal to the `x` argument
#' @prop point_at_y A function that finds the point on each line where y is equal to the `y` argument
#' @prop projection A function that returns the projected point from the point object specified in `p`
#' @prop tibble Returns a tibble (data frame) with object parameters, one row for each line in the line object
#' @export
#' @returns ob_line object
#' @examples
#' l1 <- ob_line(slope = 0.5, intercept = 1)
#' # A vertical line
#' l2 <- ob_line(xintercept = 2)
#' ggdiagram() + l1 + l2 + intersection(l1, l2)
#' # In general form, a * x + b * y + c = 0
#' ob_line(a = 1, b = 2, c = -4)@slope
#' @template properties
ob_line <- S7::new_class(
  "ob_line",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ln_props$primary,
    !!!ln_props$styles,
    !!!ln_props$derived,
    !!!ln_props$funs,
    !!!ln_props$info
  ),
  constructor = function(
    slope = numeric(0),
    intercept = numeric(0),
    xintercept = numeric(0),
    a = numeric(0),
    b = numeric(0),
    c = numeric(0),
    alpha = numeric(0),
    color = character(0),
    lineend = numeric(0),
    linejoin = numeric(0),
    linewidth = numeric(0),
    linetype = numeric(0),
    style = S7::class_missing,
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, ln_styles)
    id <- as.character(id)

    l_style <- style +
      ob_style(
        alpha = alpha,
        color = c(color),
        lineend = lineend,
        linejoin = linejoin,
        linewidth = linewidth,
        linetype = linetype,
        id = id
      ) +
      ob_style(...)

    d <- get_non_empty_tibble(list(
      slope = slope,
      intercept = intercept,
      xintercept = xintercept,
      a = a,
      b = b,
      c = c
    ))

    d_names <- colnames(d)

    if (all(c("a", "b", "c") %in% d_names)) {
      check_ab0 <- d |>
        dplyr::mutate(ab0 = (a == 0) & (b == 0) & (c != 0)) |>
        dplyr::pull("ab0") |>
        any()
      if (check_ab0) {
        cli::cli_abort("If {.arg a} and {.arg b} are 0, {.arg c} must be 0.")
      }

      # slope = -a / b and intercept = -c / b, as in the @slope and
      # @intercept getters. Columns of d are recycled to the same length.
      if (
        "slope" %in% d_names &&
          any(!near_equal(d$slope, -d$a / d$b), na.rm = TRUE)
      ) {
        cli::cli_abort(c(
          "Some values of {.arg slope} are inconsistent with {.arg a} and {.arg b}.",
          i = "The slope of a line is {.code -a / b}."
        ))
      }
      if (
        "intercept" %in% d_names &&
          any(!near_equal(d$intercept, -d$c / d$b), na.rm = TRUE)
      ) {
        cli::cli_abort(c(
          "Some values of {.arg intercept} are inconsistent with {.arg b} and {.arg c}.",
          i = "The intercept of a line is {.code -c / b}."
        ))
      }

      # Prevent a and b from being both negative
      ab_both_negative <- -2 * ((d$a <= 0) & (d$b <= 0)) + 1
      d$a <- d$a * ab_both_negative
      d$b <- d$b * ab_both_negative
      d$c <- d$c * ab_both_negative
    } else if (any(c("a", "b", "c") %in% d_names)) {
      cli::cli_abort(c(
        "{.arg a}, {.arg b}, and {.arg c} must be given together.",
        i = "The general form of a line is {.code a * x + b * y + c = 0}."
      ))
    } else if (all(c("slope", "xintercept") %in% d_names) &&
               !("intercept" %in% d_names)) {
      # The line through (xintercept, 0) with the slope:
      # -slope * x + y + slope * xintercept = 0, or x = xintercept if the
      # slope is infinite.
      vertical <- is.infinite(d$slope)
      d$a <- ifelse(vertical, 1, -d$slope)
      d$b <- ifelse(vertical, 0, 1)
      d$c <- ifelse(vertical, -d$xintercept, d$slope * d$xintercept)
    } else if (any(c("slope", "intercept") %in% d_names)) {
      # A missing slope is 0, and a missing intercept is 0.
      if (!("slope" %in% d_names)) {
        d$slope <- 0
      }
      if (!("intercept" %in% d_names)) {
        d$intercept <- 0
      }

      if (any(is.infinite(d$slope)) || any(is.infinite(d$intercept))) {
        cli::cli_abort(c(
          "There is not enough information to make a line.",
          i = "Specify {.arg xintercept}, or {.arg a}, {.arg b}, and {.arg c}."
        ))
      }

      d$a <- d$slope * -1
      d$b <- 1
      d$c <- d$intercept * -1
    } else if ("xintercept" %in% d_names) {
      d$a <- 1
      d$b <- 0
      d$c <- d$xintercept * -1
    } else {
      d <- tibble::tibble(a = 0, b = 1, c = 0)
    }
    non_empty_list <- get_non_empty_props(l_style)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }
    S7::new_object(
      S7::S7_object(),
      a = d$a,
      b = d$b,
      c = d$c,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      lineend = d[["lineend"]] %||% lineend,
      linejoin = d[["linejoin"]] %||% linejoin,
      linewidth = d[["linewidth"]] %||% linewidth,
      linetype = d[["linetype"]] %||% linetype,
      id = d[["id"]] %||% id
    )
  }
)

S7::method(str, ob_line) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("slope", "intercept", "xintercept")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev, additional = FALSE)
}

S7::method(get_tibble, ob_line) <- function(x) {
  x@tibble |>
    dplyr::mutate(geom = ifelse(is.infinite(slope), "v", "ab"))
}

S7::method(get_tibble_defaults, ob_line) <- function(x) {
  sp <- ob_style(
    alpha = 1,
    color = diagram_option("ink"),
    lineend = "butt",
    linejoin = "round",
    linewidth = 0.5,
    linetype = 1L
  )
  d <- get_tibble(x)

  for (n in setdiff(
    colnames(d),
    c("slope", "intercept", "xintercept", "geom", "a", "b", "c")
  )) {
    d[is.na(dplyr::pull(d, n)), n] <- S7::prop(sp, n)
  }
  d


}

S7::method(as.geom, ob_line) <- function(x, ...) {
  overrides <- get_non_empty_props(quiet_style(...))
  get_tibble_defaults(x) |>
    tidyr::nest(.by = geom, .key = "d") |>
    dplyr::mutate(
      a = ifelse(
        geom == "ab",
        c(abline_aesthetics_list),
        c(vline_aesthetics_list)
      ),
      output = purrr::map2(d, a, make_geom_helper, user_overrides = overrides)
    ) |>
    dplyr::pull(output)
}

S7::method(equation, ob_line) <- function(
  x,
  type = c("y", "general", "parametric"),
  output = c("markdown", "latex"),
  digits = 2
) {
  type <- rlang::arg_match(type, error_call = rlang::caller_env())
  output <- rlang::arg_match(output, error_call = rlang::caller_env())
  ex <- emphasis("x", output)
  ey <- emphasis("y", output)
  et <- emphasis("t", output)
  linebreak <- ifelse(output == "markdown", "<br>", "\\\\ ")
  # terms with coefficients of 0 or 1 are simplified (e.g., "y = x", not
  # "y = 1x - 0")
  expr <- function(coefs, vars) {
    linear_expression(coefs, vars, digits = digits, output = output)
  }
  vertical <- x@b == 0

  if (type == "y") {
    eq <- paste0(ey, " = ", expr(list(x@slope, x@intercept), c(ex, "")))
    eq[vertical] <- paste0(
      ex,
      " = ",
      expr(list(x@xintercept[vertical]), "")
    )
  } else if (type == "general") {
    eq <- paste0(expr(list(x@a, x@b, x@c), c(ex, ey, "")), " = 0")
  } else if (type == "parametric") {
    eq <- paste0(
      ey,
      " = ",
      expr(list(x@slope, x@intercept), c(et, "")),
      linebreak,
      ex,
      " = ",
      et
    )
    eq[vertical] <- paste0(
      ey,
      " = ",
      et,
      linebreak,
      ex,
      " = ",
      expr(list(x@xintercept[vertical]), "")
    )
  }
  eq
}


S7::method(projection, list(ob_point, ob_line)) <- function(p, object, ...) {
  ab <- object@a * object@a + object@b * object@b
  xp <- (object@b *
    object@b *
    p@x -
    object@b * object@a * p@y -
    object@a * object@c) /
    ab
  yp <- (object@a *
    object@a *
    p@y -
    object@a * object@b * p@x -
    object@b * object@c) /
    ab
  ob_point(xp, yp, style = p@style, ...)
}

S7::method(`[`, ob_line) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  slice_styles(x@tibble, i) |>
    dplyr::select(-c(slope, intercept, xintercept)) |>
    data2shape(ob_line)
}

S7::method(`==`, list(ob_line, ob_line)) <- function(e1, e2) {
  # nocov start
  tol <- 1e-9
  tibble::tibble(a1 = e1@a,
                 b1 = e1@b,
                 c1 = e1@c,
                 a2 = e2@a,
                 b2 = e2@b,
                 c2 = e2@c) |>
    dplyr::mutate(cond1 = abs(a1 * b2 - a2 * b1) < tol,
                  cond2 = abs(a1 * c2 - a2 * c1) < tol,
                  cond3 = abs(b1 * c2 - b2 * c1) < tol,
                  isequal = cond1 & cond2 & cond3) |>
    dplyr::pull(isequal)
  # nocov end
}

# Place ----

#' Lines moved to other places, with their styles and ids
#'
#' Several lines can go to one place, and one line to several.
#' @param x,l `ob_line` objects: the lines, and their places
#' @keywords internal
#' @noRd
move_lines <- function(x, l) {
  n <- max(x@length, l@length)
  x@a <- rep_len(l@a, n)
  x@b <- rep_len(l@b, n)
  x@c <- rep_len(l@c, n)
  x
}
