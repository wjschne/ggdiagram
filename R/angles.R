num2turn <- function(x, object_name) {
  e2_class <- rlang::arg_match(
    object_name,
    c("degree", "radian", "turn", "ob_angle")
  )
  denominator <- switch(
    e2_class,
    degree = 360,
    radian = 2 * pi,
    turn = 1,
    ob_angle = 1
  )
  x / denominator
}

# The unit in which numbers combined or compared with an angle are read. A
# plain ob_angle has no unit of its own, and is made from turns.
angle_unit <- function(x) {
  unit <- S7::S7_class(x)@name
  if (unit == "ob_angle") "turn" else unit
}

# Angle ----
#' ob_angle
#'
#' Creates an angle in the metric of radians, degrees, and turns.
#'
#' Angles turns can be any real number, but degrees are displayed as values between -360 and +360, and radians are between -2pi and +2pi.
#'
#' A number added to, subtracted from, or multiplying an angle is read in the angle's unit. The sum or difference of two angles has the unit of the first, as with [c()]. The quotient of two angles is the ratio of their sizes, a number. Two angles cannot be multiplied or raised to a power.
#' @param .data a real number indicating the number of turns.
#' @param radian radians
#' @param degree degrees
#' @param turn proportion of full turns of a circle (1 turn = 2 * pi radians)
#' @prop positive if angle is negative, adds a full turn to ensure the angle is positive
#' @prop negative if angle is positive, subtracts a full turn to ensure the angle is negative
#' @prop upright Converts angle to an "upright" position so that text is never upside down (i.e., 91--270 degrees is flipped to )
#' @export
#' @returns ob_angle
#' @examples
#' # Three Different ways to make a right angle
#' ## 90 degrees
#' degree(90)
#'
#' ## half pi radians
#' radian(0.5 * pi)
#'
#' ## A quarter turn
#' turn(0.25)
#'
#' # Operations
#' degree(30) + degree(20)
#' degree(350) + degree(20)
#' degree(30) - degree(30)
#' degree(30) - degree(50)
#'
#' degree(30) * 2
#' degree(30) / 3
#'
#' radian(1) + 1 # added or subtracted numbers are radians
#' degree(10) + 10 # added or subtracted numbers are degrees
#' turn(0.25) + 0.25 # added or subtracted numbers are turns
#'
#' degree(30) + radian(pi) # the unit of the first angle
#' degree(90) / degree(30) # a ratio: 3
#'
#' # Trigonometric functions work as normal
#' sin(degree(30))
#' cos(degree(30))
#' tan(degree(30))
ob_angle <- new_class(
  name = "ob_angle",
  package = "ggdiagram",
  parent = class_double,
  properties = list(
    degree = new_property(
      class_numeric,
      getter = function(self) {
        (c(self) %% ifelse(c(self) < 0, -1, 1)) * 360
      },
      setter = function(self, value) {
        S7_data(self, TRUE) <- value / 360
        self
      }
    ),
    radian = new_property(
      class_numeric,
      getter = function(self) {
        (c(self) %% ifelse(c(self) < 0, -1, 1)) * (2 * pi)
      },
      setter = function(self, value) {
        S7_data(self, TRUE) <- value / (2 * pi)
        self
      }
    ),
    turn = new_property(
      class_numeric,
      getter = function(self) {
        (c(self) %% ifelse(c(self) < 0, -1, 1))
      },
      setter = function(self, value) {
        S7_data(self, TRUE) <- value
        self
      }
    ),
    positive = new_property(getter = \(self) {
      trn <- rep(0, length(c(self)))
      trn[self@turn < 0] <- floor(c(self))[self@turn < 0]
      self + turn(abs(trn))
    }),
    negative = new_property(getter = \(self) {
      trn <- rep(0, length(c(self)))
      trn[self@turn > 0] <- floor(c(self))[self@turn > 0] + 1
      self + turn(-abs(trn))
    }),
    upright = new_property(getter = \(self) {
      p <- c(self@positive)
      p[p > 0.25 & p <= 0.75] <- p[p > 0.25 & p <= 0.75] + 0.5
      S7::convert(ob_angle(p)@positive, S7::S7_class(self))
    })
  ),
  constructor = function(
    .data = numeric(0),
    degree = numeric(0),
    radian = numeric(0),
    turn = numeric(0)
  ) {
    if (is.character(.data)) {
      .data <- cardinalpoint(.data) / 360
    }

    if (length(.data) == 0) {
      if (length(degree) > 0) {
        .data = degree / 360
      } else if (length(radian) > 0) {
        .data = 0.5 * radian / pi
      } else if (length(turn) > 0) {
        .data = turn
      }
    }
    new_object(.data)
  }
)


ob_angle_or_numeric <- S7::new_union(S7::class_numeric, ob_angle)

#' The `angle` property of a shape: a number set with `@` is read as
#' degrees, as constructors read it (ARG-4), and stored as an `ob_angle`.
#' Before, `x@angle <- 45` kept the plain number, which `[<-` then read as
#' turns, so `restyle(dg, "observed", angle = 45)` had no effect.
#' @keywords internal
#' @noRd
angle_property <- function(default = 0) {
  S7::new_property(
    ob_angle_or_numeric,
    default = default,
    setter = function(self, value) {
      if (is.numeric(value) && !S7::S7_inherits(value, ob_angle)) {
        value <- degree(value)
      }
      self@angle <- value
      self
    }
  )
}
ob_angle_or_character <- S7::new_union(S7::class_character, ob_angle)

# Angle wrappers ----
# degree ----
#' degree class
#'
#' @rdname ob_angle
#' @export
degree <- S7::new_class(
  name = "degree",
  package = "ggdiagram",
  parent = ob_angle,
  constructor = function(degree = numeric(0)) {
    if (is.character(degree)) {
      degree <- cardinalpoint(degree)
    }
    if (S7::S7_inherits(degree, ob_angle)) {
      degree <- c(degree) * 360
    }
    S7::new_object(ob_angle(degree / 360))
  }
)

# radian ----
#' radian class
#'
#' @rdname ob_angle
#' @export
radian <- S7::new_class(
  name = "radian",
  package = "ggdiagram",
  parent = ob_angle,
  constructor = function(radian = numeric(0)) {
    if (is.character(radian)) {
      radian <- cardinalpoint(radian) * pi / 180
    }
    if (S7::S7_inherits(radian, ob_angle)) {
      radian <- c(radian) * 2 * pi
    }
    S7::new_object(ob_angle(radian / (2 * pi)))
  }
)

# turn ----
#' turn class
#'
#' @rdname ob_angle
#' @export
turn <- S7::new_class(
  name = "turn",
  package = "ggdiagram",
  parent = ob_angle,
  constructor = function(turn = numeric(0)) {
    if (is.character(turn)) {
      turn <- cardinalpoint(turn) / 360
    }
    if (S7::S7_inherits(turn, ob_angle)) {
      turn <- c(turn)
    }
    S7::new_object(ob_angle(turn))
  }
)

# arithmetic ----
purrr::walk(list(base::`+`, `-`, `*`, `/`, `^`), \(operator) {
  # method<- replaces this binding; keep operator callable in the methods.
  generic <- operator

  S7::method(generic, list(ob_angle, S7::class_numeric)) <- function(e1, e2) {
    # nocov start
    d <- num2turn(
      operator(
        S7::prop(
          e1,
          angle_unit(e1)
        ),
        e2
      ),
      angle_unit(e1)
    )

    S7::S7_data(e1) <- d
    e1
    # nocov end
  }

  S7::method(generic, list(S7::class_numeric, ob_angle)) <- function(e1, e2) {
    # nocov start
    d <- num2turn(
      operator(
        e1,
        S7::prop(
          e2,
          angle_unit(e2)
        )
      ),
      angle_unit(e2)
    )

    S7::S7_data(e2) <- d
    e2
    # nocov end
  }
})

# Arithmetic between two angles: a sum or difference keeps the unit of the
# first angle, as `c()` does; a quotient is the ratio of their sizes, a plain
# number; a product or power of two angles is not an angle, so it is an error.
purrr::walk(list(base::`+`, `-`), \(operator) {
  generic <- operator
  S7::method(generic, list(ob_angle, ob_angle)) <- function(e1, e2) {
    # nocov start
    S7::S7_data(e1) <- operator(c(e1), c(e2))
    e1
    # nocov end
  }
})

# Assigned through a local `generic`, so that `method<-` does not bind `/` in
# the package namespace and mask base `/` for the files collated after this.
local({
  generic <- base::`/`
  S7::method(generic, list(ob_angle, ob_angle)) <- function(e1, e2) {
    c(e1) / c(e2) # nocov
  }
})

purrr::walk(list(base::`*`, base::`^`), \(operator) {
  generic <- operator
  S7::method(generic, list(ob_angle, ob_angle)) <- function(e1, e2) {
    # nocov start
    cli::cli_abort(
      c(
        "Two angles cannot be multiplied or raised to a power.",
        i = "Multiply an angle by a number (e.g., {.code degree(30) * 2}), or use {.code c(x)} for its size in turns."
      ),
      call = rlang::caller_env()
    )
    # nocov end
  }
})

# equality ----
# A number compared with an angle is read in the angle's unit, as in arithmetic
# (ARG-4a).
S7::method(`==`, list(ob_angle, ob_angle)) <- function(e1, e2) {
  abs(c(e1) - c(e2)) <= .Machine$double.eps # nocov
}

S7::method(`==`, list(ob_angle, S7::class_numeric)) <- function(e1, e2) {
  abs(c(e1) - num2turn(e2, angle_unit(e1))) <= .Machine$double.eps # nocov
}

S7::method(`==`, list(S7::class_numeric, ob_angle)) <- function(e1, e2) {
  abs(num2turn(e1, angle_unit(e2)) - c(e2)) <= .Machine$double.eps # nocov
}


S7::method(`!=`, list(ob_angle, ob_angle)) <- function(e1, e2) {
  abs(c(e1) - c(e2)) > .Machine$double.eps # nocov
}

S7::method(`!=`, list(ob_angle, S7::class_numeric)) <- function(e1, e2) {
  !(e1 == e2) # nocov
}

S7::method(`!=`, list(S7::class_numeric, ob_angle)) <- function(e1, e2) {
  !(e1 == e2) # nocov
}

purrr::walk(
  list(`<`, `<=`, `>`, `>=`),
  \(operator) {
    # method<- replaces this binding; keep operator callable in the methods.
    generic <- operator

    # nocov start
    S7::method(generic, list(ob_angle, ob_angle)) <- function(e1, e2) {
      operator(c(e1), c(e2))
    }
    S7::method(generic, list(ob_angle, S7::class_numeric)) <- function(e1, e2) {
      operator(c(e1), num2turn(e2, angle_unit(e1)))
    }
    S7::method(generic, list(S7::class_numeric, ob_angle)) <- function(e1, e2) {
      operator(num2turn(e1, angle_unit(e2)), c(e2))
    }
  } # nocov end
)

# Trigonometry ----
S7::method(cos, ob_angle) <- function(x) {
  cospi(c(x) * 2)
}
S7::method(sin, ob_angle) <- function(x) {
  sinpi(c(x) * 2)
}
S7::method(tan, ob_angle) <- function(x) {
  tanpi(c(x) * 2)
}

# Angle Conversions ----
# S7::method(convert, list(S7::class_numeric, degree)) <- function(from, to) {
#   degree(from * 360)
# }
# S7::method(convert, list(S7::class_numeric, turn)) <- function(from, to) {
#   turn(from)
# }
# #
# S7::method(convert, list(S7::class_numeric, radian)) <- function(from, to) {
#   radian(from * 2 * pi)
# }

S7::method(str, ob_angle) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = c(".data", "positive", "negative"),
  ...
) {
  # in the angle's own units (e.g., "45°"), as for radians and turns
  print(as.character(object))
  invisible(object)
}

S7::method(print, degree) <- function(x, ...) {
  print(as.character(x))
  # invisible(object)
}

S7::method(str, radian) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = c(".data", "turn", "degree", "positive", "negative"),
  ...
) {
  print(as.character(object))
  invisible(object)
}

S7::method(str, turn) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = c(".data", "degree", "radian", "positive", "negative"),
  ...
) {
  print(as.character(object))
  invisible(object)
}

# as.character ----

S7::method(as.character, ob_angle) <- function(
  x,
  ...,
  digits = NULL,
  type = NULL
) {
  # underlying data
  d <- c(x)
  if (length(d) == 0) {
    return(character(0))
  }
  if (!is.null(type)) {
    if (type == "degree" || type == "ggdiagram::degree") {
      x <- degree(x)
    }
    if (type == "radian" || type == "ggdiagram::radian") {
      x <- radian(x)
    }
    if (type == "turn" || type == "ggdiagram::turn") x <- turn(x)
  }

  if (inherits(x, "ggdiagram::radian")) {
    if (is.null(digits)) {
      digits <- 2
    }
    x <- paste0(
      ifelse(
        abs(x@radian - pi) < .Machine$double.eps * 2,
        "",
        ifelse(
          abs(x@radian + pi) < .Machine$double.eps * 2,
          "\u2212",
          signs::signs(
            x@turn * 2,
            accuracy = 10^(-1 * digits),
            drop0trailing = TRUE
          )
        )
      ),
      "\u03C0"
    )
  }

  if (inherits(x, "ggdiagram::turn")) {
    if (is.null(digits)) {
      digits <- 2
    }
    x <- round_probability(x@turn, accuracy = 10^(-1 * digits))
  }

  if (inherits(x, "ggdiagram::ob_angle") || inherits(x, "ggdiagram::degree")) {
    if (is.null(digits)) {
      digits <- 0
    }
    x <- paste0(
      signs::signs(x@degree, accuracy = 10^(-1 * digits), drop0trailing = TRUE),
      "\u00B0"
    )
  }
  # Handle missing data
  x[is.na(d)] <- NA_character_

  x
}

# subset ----
S7::method(`[`, ob_angle) <- function(x, i) {
  S7::S7_data(x) <- c(x)[i]
  x
}

# combine ----
#' Combine angles
#'
#' `c()` of two or more values, the first an angle, makes one angle of the
#' class of the first (e.g., `c(degree(25), degree(120))` is
#' `degree(c(25, 120))`). Other angles are converted, and numbers are taken
#' in the first angle's unit. `c()` of a single angle gives its value in
#' turns, as before.
#' @param ... angles (and numbers)
#' @returns an angle, or a number in turns for a single angle
#' @keywords internal
#' @export
`c.ggdiagram::ob_angle` <- function(...) {
  args <- list(...)
  if (length(args) == 1) {
    # as base c() does, keep only names
    d <- S7::S7_data(args[[1]])
    attributes(d) <- if (is.null(names(d))) NULL else list(names = names(d))
    return(d)
  }
  first <- args[[1]]
  # the size of one unit of the first angle, in turns
  unit <- if (S7::S7_inherits(first, degree)) {
    1 / 360
  } else if (S7::S7_inherits(first, radian)) {
    1 / (2 * pi)
  } else {
    1
  }
  turns <- unlist(lapply(args, \(a) {
    if (S7::S7_inherits(a, ob_angle)) c(a) else as.numeric(a) * unit
  }))
  S7::S7_data(first) <- turns
  first
}

# unbind ----
S7::method(unbind, ob_angle) <- function(x) {
  purrr::map(seq_len(length(x)), \(i) x[i])
}

S7::method(bind, ob_angle) <- function(x, ...) {
  x
}

#' @export
`[<-.ggdiagram::ob_angle` <- function(x, i, value) {
  d <- c(x)
  d[i] <- c(value)
  S7::S7_data(x) <- d
  x
}
