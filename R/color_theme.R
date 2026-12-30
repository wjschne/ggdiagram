# Color themes ----

#' A set of colors for diagrams, made by color_theme()
#'
#' @keywords internal
#' @noRd
class_color_theme <- S7::new_class(
  name = "class_color_theme",
  package = "ggdiagram",
  properties = list(
    # the name of the theme it started from
    name = S7::class_character,
    ink = S7::class_character,
    paper = S7::class_character,
    fill = S7::class_character,
    second = S7::class_character,
    third = S7::class_character,
    colors = S7::class_character
  )
)

# `colors` were searched for (2026-12-30): the first two were chosen, and the
# others are those that are furthest apart, for the pair that is least so in
# normal vision or with any of three kinds of color blindness, among colors
# with a contrast with the paper of at least 4.5 to 1.
color_themes <- list(
  temple = list(
    ink = "#000000",
    paper = "#FFFFFF",
    fill = "#FFF2E8",
    second = "#DEEFEC",
    third = "#A41E35",
    colors = c("#A41E35", "#2B6F8A", "#4417BC", "#650035", "#44176F", "#8A5AC6")
  ),
  gray = list(
    ink = "#000000",
    paper = "#FFFFFF",
    fill = "#FFFFFF",
    second = "#D9D9D9",
    third = "#595959",
    colors = character(0)
  ),
  ocean = list(
    ink = "#16324F",
    paper = "#FFFFFF",
    fill = "#E6F0F8",
    second = "#A9D3E9",
    third = "#1F6391",
    colors = c("#1F6391", "#A8501B", "#321489", "#9052D6", "#69000C", "#6D0A53")
  ),
  warm = list(
    ink = "#40302B",
    paper = "#FCF7EC",
    fill = "#F6E7CC",
    second = "#B4CFAC",
    third = "#9C4A2F",
    colors = c("#9C4A2F", "#2F6B7A", "#814FBC", "#4417BC", "#51076B", "#69000C")
  ),
  slate = list(
    ink = "#F3EFE4",
    paper = "#17223B",
    fill = "#263859",
    second = "#2E6E73",
    third = "#F2B66D",
    colors = c("#F2B66D", "#7FB8F0", "#EC6184", "#E7F23E", "#40F5E4", "#9280F6")
  )
)

#' Colors that go together in a diagram
#'
#' A color theme sets the colors of lines, text, the page, and shapes all at
#' once. To use one for every diagram, set the option `ggdiagram.theme` to its
#' name:
#'
#' ```r
#' options(ggdiagram.theme = "ocean")
#' ```
#'
#' The themes are:
#'
#' * `"temple"`: cream, pale blue, and cherry red on white
#' * `"gray"`: white and two grays, for printing in black and white
#' * `"ocean"`: blues on white
#' * `"warm"`: earth tones on a cream page
#' * `"slate"`: light lines on dark blue, for slides
#'
#' A color given in the code is used instead of the theme's, and so are the
#' options `ggdiagram.ink`, `ggdiagram.paper`, and `ggdiagram.fill`.
#'
#' With a theme, [ob_path_diagram()] colors variables by construct or by role
#' (see its argument `color_by`), and [ob_graph()] gives exposures the `second`
#' fill and outcomes the `third`. Other shapes have the main `fill`. To give
#' one another color of the theme, use the theme's properties (e.g.,
#' `ob_circle(fill = color_theme()@second)`).
#'
#' `color_theme()` with no arguments is the theme in use, or `"gray"` if there
#' is none. To make a theme of your own, start from one and change some of its
#' colors: `options(ggdiagram.theme = color_theme("ocean", fill = "ivory"))`.
#' @param base the name of the theme to start from, or a theme. The default is
#'   the theme in use.
#' @param ink the color of lines, outlines, and text
#' @param paper the color of the page
#' @param fill the fill of most shapes
#' @param second,third fills for shapes that differ from most
#' @param colors colors for telling the parts of a diagram apart, such as the
#'   constructs of a path diagram. They are used for lines and text, and
#'   lighter versions (darker on a dark page) as fills. `character(0)` is none.
#' @returns a color theme, with the properties `@name` (that of the theme it
#'   started from), `@ink`, `@paper`, `@fill`, `@second`, `@third`, and
#'   `@colors`
#' @seealso [ggdiagram_options], and [choose_options()] to try the themes
#' @export
#' @examples
#' old <- options(ggdiagram.theme = "ocean")
#' model <- "F =~ .8*x1 + .7*x2 + .6*x3
#'           G =~ .7*x4 + .8*x5 + .6*x6
#'           G ~ .5*F"
#' ggdiagram(font_size = 14) + ob_path_diagram(model)
#' options(old)
color_theme <- function(
  base = NULL,
  ink = NULL,
  paper = NULL,
  fill = NULL,
  second = NULL,
  third = NULL,
  colors = NULL
) {
  base <- base %||% theme_now() %||% "gray"
  if (!S7::S7_inherits(base, class_color_theme)) {
    base <- rlang::arg_match(base, names(color_themes))
    base <- rlang::inject(class_color_theme(name = base, !!!color_themes[[base]]))
  }
  given <- list(ink = ink, paper = paper, fill = fill, second = second, third = third)
  for (part in names(given)) {
    color <- given[[part]]
    if (is.null(color)) {
      next
    }
    if (!is_one_color(color)) {
      cli::cli_abort("{.arg {part}} must be one color, not {.obj_type_friendly {color}}.")
    }
    S7::prop(base, part) <- as.character(color)
  }
  if (!is.null(colors)) {
    colors <- if (S7::S7_inherits(colors, class_color)) colors@color else colors
    if (!is.character(colors) || !all(vapply(colors, is_one_color, logical(1)))) {
      cli::cli_abort("{.arg colors} must be colors, not {.obj_type_friendly {colors}}.")
    }
    base@colors <- unname(as.character(colors))
  }
  if (contrast_ratio(base@ink, base@paper) < readable_contrast) {
    cli::cli_warn(
      "Text and lines will be hard to read: the contrast of {.arg ink} ({base@ink}) with {.arg paper} ({base@paper}) is under {readable_contrast} to 1.",
      class = "ggdiagram_low_contrast"
    )
  }
  base
}

S7::method(print, class_color_theme) <- function(x, ...) {
  cat("<color_theme> ", x@name, "\n", sep = "")
  for (part in names(color_themes[[1]])) {
    value <- S7::prop(x, part)
    value <- if (length(value) == 0) "none" else paste(value, collapse = " ")
    cat("  ", format(part, width = 7), value, "\n", sep = "")
  }
  invisible(x)
}

#' The color theme that the option `ggdiagram.theme` sets, or `NULL`
#' @keywords internal
#' @noRd
theme_now <- function() {
  theme <- diagram_option("theme")
  if (is.character(theme)) color_theme(theme) else theme
}

#' A color of the theme in use, or `NULL` if there is none
#' @param part a property of a color theme
#' @keywords internal
#' @noRd
theme_part <- function(part) {
  theme <- theme_now()
  if (!is.null(theme)) S7::prop(theme, part)
}

#' The code that makes a color theme
#' @keywords internal
#' @noRd
color_theme_code <- function(theme) {
  base <- color_themes[[theme@name]]
  changed <- Filter(\(part) !identical(S7::prop(theme, part), base[[part]]), names(base))
  args <- vapply(
    changed,
    \(part) paste0(part, " = ", paste(deparse(S7::prop(theme, part)), collapse = "")),
    character(1)
  )
  paste0("color_theme(", paste(c(deparse(theme@name), args), collapse = ", "), ")")
}
