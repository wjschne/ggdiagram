# class_color ----
#' color class
#'
#' Useful for manipulating colors in R.
#' @param color character (R color or hex code)
#' @prop transparentize function to return the color with a new transparency (i.e., alpha)
#' @prop lighten function to return a lighter color by mixing it with white. Its `amount` (default 0.2) is the share of white, from 0 (the color itself) to 1 (white). On a white background, `@lighten(a)` looks like `@transparentize(1 - a)` but is solid.
#' @prop darken function to return a darker color by mixing it with black. Its `amount` (default 0.2) is the share of black, from 0 (the color itself) to 1 (black).
#' @param hue get or set the hue of a color (i.e., the h in the hsv model)
#' @param saturation get or set the saturation of a color (i.e., the s in the hsv model)
#' @param brightness get or set the brightness of a color (i.e., the v in the hsv model)
#' @param alpha get or set the transparency of a color
#' @param id character identifier, one for each color. If not given, the names of `color` are used, so that `class_color(c(a = "red", b = "blue"))["b"]` is blue. Colors made from others with `@transparentize()`, `@lighten()`, `@darken()`, or `[` keep their ids. The colors themselves are unnamed (e.g., in `c(x)` and `x@color`).
#' @prop red Gets or sets red component of rgb color
#' @prop green Gets or sets green component of rgb color
#' @prop blue Gets or sets blue component of rgb color
#' @prop mean the average of the colors, in the OKLab color space (see [mean_color()]); `mean()` gives the same color
#' @prop tex Gets the TeX code for the color
#' @export
#' @returns class_color object
#' @examples
#' mycolor <- class_color("blue")
#' mycolor
#' # Display html hexcode
#' c(mycolor)
#' # Set transparency
#' mycolor@transparentize(0.5)
#' # Lighten color
#' mycolor@lighten(0.5)
#' # Darken color
#' mycolor@darken(0.5)
class_color <- S7::new_class(
  name = "class_color",
  parent = S7::class_character,
  package = "ggdiagram",
  properties = list(
    color = S7::new_property(
      class = S7::class_character,
      getter = function(self) {
        as.character(self)
      }
    ),
    transparentize = S7::new_property(
      class = S7::class_function,
      getter = function(self) {
        \(alpha = 0.5) {
          class_color(
            scales::alpha(alpha = alpha, colour = c(self)),
            id = self@id
          )
        }
      }
    ),
    lighten = S7::new_property(
      class = S7::class_function,
      getter = function(self) {
        \(amount = 0.2) {
          # amount is the share of white, as it is the share of black in
          # @darken(); tinter::lighten() takes the share of the color kept
          tibble::tibble(amount = amount, x = c(self)) |>
            purrr::pmap(\(amount, x) {
              if (amount == 0) {
                x
              } else if (amount == 1) {
                "#FFFFFF"
              } else {
                tinter::lighten(x = x, amount = 1 - amount)
              }
            }) |>
            unlist() |>
            class_color(id = self@id)
        }
      }
    ),
    darken = S7::new_property(
      class = S7::class_function,
      getter = function(self) {
        \(amount = 0.2) {
          tibble::tibble(amount = amount, x = c(self)) |>
            purrr::pmap(\(amount, x) {
              if (amount == 0) {
                return(x)
              } else {
                tinter::darken(x = x, amount = amount)
              }
            }) |>
            unlist() |>
            class_color(id = self@id)
        }
      }
    ),
    saturation = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(c(self), channel = "s", space = "hsv")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          colour = c(self),
          value = value,
          channel = "s",
          space = "hsv"
        )
        self
      }
    ),
    hue = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(colour = c(self), channel = "h", space = "hsv")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          c(self),
          value,
          channel = "h",
          space = "hsv"
        )
        self
      }
    ),
    brightness = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(c(self), channel = "v", space = "hsv")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          colour = c(self),
          value = value,
          channel = "v",
          space = "hsv"
        )
        self
      }
    ),
    alpha = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(c(self), channel = "alpha", space = "hsv")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          colour = c(self),
          value = value,
          channel = "alpha",
          space = "hsv"
        )
        self
      }
    ),
    red = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(colour = c(self), channel = "r", space = "rgb")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          c(self),
          value,
          channel = "r",
          space = "rgb"
        )
        self
      }
    ),
    green = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(colour = c(self), channel = "g", space = "rgb")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          c(self),
          value,
          channel = "g",
          space = "rgb"
        )
        self
      }
    ),
    blue = S7::new_property(
      class = S7::class_integer,
      getter = function(self) {
        farver::get_channel(colour = c(self), channel = "b", space = "rgb")
      },
      setter = function(self, value) {
        S7::S7_data(self) <- farver::set_channel(
          c(self),
          value,
          channel = "b",
          space = "rgb"
        )
        self
      }
    ),
    mean = S7::new_property(getter = \(self) {
      class_color(average_color(c(self)))
    }),
    tex = S7::new_property(getter = function(self) {
      paste0("\\color[HTML]{", substring(self@color, 2, 7), "}")
    }),
    id = S7::class_character
  ),
  constructor = function(
    color = character(0),
    hue = NULL,
    saturation = NULL,
    brightness = NULL,
    alpha = NULL,
    id = character(0)
  ) {
    # a named vector of colors names each color (see @param id)
    if (length(id) == 0 && !is.null(names(color))) {
      id <- names(color)
      id[is.na(id)] <- ""
    }
    color <- unname(color)
    if (length(color) == 0) {
      decoded <- farver::decode_colour("red", alpha = TRUE, to = "hsv")
    } else {
      decoded <- farver::decode_colour(color, alpha = TRUE, to = "hsv")
    }

    d <- tibble::as_tibble(decoded) |> as.list()

    if (!is.null(hue)) {
      # Make sure hue is between 0 and 360
      hue <- degree(hue)@positive@degree
      # Make sure hue is of same length as color
      max_length <- lengths(d) |> max()
      if (max_length == 1 || max_length == length(hue) || length(hue) == 1) {
        d$h <- hue
      } else {
        cli::cli_abort("{.arg hue} must have length 1 or the same length as {.arg color} ({max_length}), not {length(hue)}.")
      }
    }

    if (!is.null(saturation)) {
      # Make sure saturation is between 0 and 1
      saturation <- ifelse(abs(saturation) > 1, 1, abs(saturation))
      # Make sure saturation is of same length as color
      max_length <- lengths(d) |> max()
      if (
        max_length == 1 ||
          max_length == length(saturation) ||
          length(saturation) == 1
      ) {
        d$s <- saturation
      } else {
        cli::cli_abort("{.arg saturation} must have length 1 or the same length as {.arg color} ({max_length}), not {length(saturation)}.")
      }
    }

    if (!is.null(brightness)) {
      # Make sure brightness is between 0 and 1
      brightness <- ifelse(abs(brightness) > 1, 1, abs(brightness))
      # Make sure brightness is of same length as color
      max_length <- lengths(d) |> max()
      if (
        max_length == 1 ||
          max_length == length(brightness) ||
          length(brightness) == 1
      ) {
        d$v <- brightness
      } else {
        cli::cli_abort("{.arg brightness} must have length 1 or the same length as {.arg color} ({max_length}), not {length(brightness)}.")
      }
    }

    if (!is.null(alpha)) {
      # Make sure alpha is between 0 and 1
      alpha <- ifelse(abs(alpha) > 1, 1, abs(alpha))
      # Make sure alpha is of same length as color
      max_length <- lengths(d) |> max()
      if (
        max_length == 1 || max_length == length(alpha) || length(alpha) == 1
      ) {
        d$alpha <- alpha
      } else {
        cli::cli_abort("{.arg alpha} must have length 1 or the same length as {.arg color} ({max_length}), not {length(alpha)}.")
      }
    }

    decoded <- tibble::as_tibble(d) |> as.matrix()

    S7::new_object(
      unname(farver::encode_colour(
        decoded[, c("h", "s", "v"), drop = FALSE],
        alpha = decoded[, "alpha"],
        from = "hsv"
      )),
      id = id
    )
  }
)

class_color_or_character <- S7::new_union(class_color, S7::class_character)

S7::method(str, class_color) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c(".data", "color")),
  ...
) {
  str_properties(
    object,
    omit = omit,
    nest.lev = nest.lev
  )
}

S7::method(`[`, class_color) <- function(x, i) {
  i <- character_index(i, x@id)
  # ids that name each color are subset with them
  if (length(x@id) == length(c(x))) {
    x@id <- x@id[i]
  }
  S7::S7_data(x) <- c(x)[i]
  x
}

S7::method(mean, class_color) <- function(x, ...) {
  class_color(average_color(c(x)))
}

#' Average across colors
#'
#' Averages colors in the OKLab color space, in which arrow gradients and
#' shades are blended, so the mean of two colors is the color halfway along
#' a gradient between them. Opacities are averaged as well. `mean()` and the
#' `@mean` property of a [class_color] give the same color.
#'
#' @param x colors (R color names, hex codes, or a [class_color])
#'
#' @returns a hex code
#' @export
#'
#' @examples
#' color_A <- "dodgerblue"
#' color_B <- "violet"
#' mean_color(c(color_A, color_B))
mean_color <- function(x) {
  if (S7::S7_inherits(x, class_color)) {
    x <- c(x)
  }
  average_color(x)
}

# The mean of colors in OKLab (see mean_color())
average_color <- function(x) {
  m <- farver::decode_colour(x, alpha = TRUE, to = "oklab")
  if (anyNA(m)) {
    cli::cli_abort(
      "Colors to average must not be missing.",
      call = rlang::caller_env(2)
    )
  }
  m <- colMeans(m)
  unname(farver::encode_colour(
    t(m[c("l", "a", "b")]),
    alpha = m[["alpha"]],
    from = "oklab"
  ))
}

# prop_color ----
# A character property for colors that stores a class_color as plain text,
# so that setting a color with @ gives what the constructors give. Without
# it, a class_color passes as character and a vector of them cannot be
# bound with text when the shapes are drawn.
prop_color <- function(name) {
  S7::new_property(
    S7::class_character,
    setter = function(self, value) {
      if (S7::S7_inherits(value, class_color)) {
        value <- c(value)
      }
      S7::prop(self, name) <- value
      self
    }
  )
}

# latex_color ----
#' Surround TeX expression with a color command
#'
#' @param x TeX expression
#' @param color color
#'
#' @returns string
#' @export
#'
#' @examples
#' latex_color("X^2", "red")
latex_color <- function(x, color) {
  if (!S7::S7_inherits(color, class_color)) {
    color <- class_color(color)
  }
  paste0("{", color@tex, " ", x, "}", recycle0 = TRUE)
}
