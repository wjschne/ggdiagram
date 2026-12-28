# Package options ----

#' Options of ggdiagram
#'
#' Options change ggdiagram's defaults, so that a preference is stated once
#' rather than in every diagram.
#'
#' Set them with [options()], best at the top of a script or document (after
#' `library(ggdiagram)`), where anyone who runs it gets the same diagrams:
#'
#' ```r
#' options(
#'   ggdiagram.font_family = "serif",
#'   ggdiagram.residuals = "lisrel"
#' )
#' ```
#'
#' Options set in an `.Rprofile` file apply to every session on that computer
#' only. Whatever is given in the code (an argument, or a style) is used
#' instead of an option. Objects keep the defaults they were made with, so set
#' options before making them. `NULL` restores ggdiagram's default (e.g.,
#' `options(ggdiagram.font_size = NULL)`).
#'
#' | Option | Sets | Default |
#' |:--|:--|:--|
#' | `ggdiagram.font_family` | the font of [ggdiagram()] plots | `"sans"` |
#' | `ggdiagram.font_size` | the font size of [ggdiagram()] plots, in points | `11` |
#' | `ggdiagram.linewidth` | the line width of [ggdiagram()] plots | `0.5` |
#' | `ggdiagram.point_size` | the size of points in [ggdiagram()] plots | `1.5` |
#' | `ggdiagram.paper` | the background color of [ggdiagram()] plots | `NULL` (that of the theme) |
#' | `ggdiagram.arrowhead` | the arrowhead: a two-column matrix, as [set_default_arrowhead()] takes | a deltoid |
#' | `ggdiagram.arrowhead_length` | the size of arrowheads: a number or a [grid::unit()], as [set_default_arrowhead_length()] takes | `7` |
#' | `ggdiagram.shrink_arrowheads` | whether arrows too short for their arrowheads get smaller ones (see [arrowhead_length()]) | `TRUE` |
#' | `ggdiagram.gradient_space` | the color space that gradients are mixed in: `"oklab"`, `"oklch"`, `"lab"`, `"lch"`, or `"rgb"` | `"oklab"` |
#' | `ggdiagram.residuals` | how [ob_path_diagram()] draws residuals: the name of a style, or a [residual_style()]. Multilevel models are drawn with `"error"` all the same. | `"variance"` |
#'
#' @name ggdiagram_options
#' @aliases ggdiagram-options
#' @seealso [ggdiagram()], [set_default_arrowhead()], [residual_style()], and
#'   [redefault()] to make a version of a function with other defaults
#' @examples
#' old <- options(ggdiagram.paper = "#FFF2E8", ggdiagram.linewidth = 1)
#' ggdiagram() + ob_circle(label = "A")
#' # restore the previous settings
#' options(old)
NULL

is_one_positive <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x > 0
}

# Each option: its default (a function, so that it is worked out when it is
# needed), a check of a value, and what the value must be, for the error
diagram_options <- list(
  font_family = list(
    default = \() "sans",
    check = \(x) rlang::is_string(x),
    must = "the name of a font"
  ),
  font_size = list(
    default = \() 11,
    check = is_one_positive,
    must = "one positive number"
  ),
  linewidth = list(
    default = \() 0.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  point_size = list(
    default = \() 1.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  paper = list(
    default = \() NULL,
    check = \(x) is_one_color(x),
    must = "one color"
  ),
  arrowhead = list(
    default = \() the$arrow_head,
    check = \(x) {
      S7::S7_inherits(x, class_arrowhead) || (is.numeric(x) && is.matrix(x) && ncol(x) == 2)
    },
    must = "a 2-column numeric matrix"
  ),
  arrowhead_length = list(
    default = \() 7,
    check = \(x) if (grid::is.unit(x)) length(x) == 1 else is_one_positive(x),
    must = "one positive number or a {.cls unit}"
  ),
  shrink_arrowheads = list(
    default = \() TRUE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
  ),
  gradient_space = list(
    default = \() "oklab",
    check = \(x) rlang::is_string(x, c("oklab", "oklch", "lab", "lch", "rgb")),
    must = "{.val oklab}, {.val oklch}, {.val lab}, {.val lch}, or {.val rgb}"
  ),
  residuals = list(
    default = \() "variance",
    check = \(x) {
      S7::S7_inherits(x, class_residual_style) || rlang::is_string(x, names(residual_styles))
    },
    must = "the name of a style or a {.fn residual_style}"
  )
)

#' Is x one color?
#' @keywords internal
#' @noRd
is_one_color <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) &&
    !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
}

#' The value of a package option, or its default
#'
#' The one place where options are read (CODE-6), so that each has one default
#' and a value that cannot be used is reported by the option's name.
#' @param name the option's name without `ggdiagram.`
#' @keywords internal
#' @noRd
diagram_option <- function(name) {
  option <- paste0("ggdiagram.", name)
  value <- getOption(option)
  about <- diagram_options[[name]]
  if (is.null(value)) {
    return(about$default())
  }
  if (!isTRUE(about$check(value))) {
    must <- cli::format_inline(about$must)
    cli::cli_abort(
      c(
        "The option {.code {option}} must be {must}, not {.obj_type_friendly {value}}.",
        i = "Restore its default with {.code options({option} = NULL)}."
      ),
      call = NULL
    )
  }
  if (name == "arrowhead") class_arrowhead(value) else value
}
