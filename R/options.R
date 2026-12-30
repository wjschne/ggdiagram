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
#' | `ggdiagram.short_label` | the most characters of a label that is level on its segment or straight connector; longer ones slope beside it | `5` |
#' | `ggdiagram.theme` | the colors that are not given or set by another option: `"temple"`, `"gray"`, `"ocean"`, `"warm"`, `"slate"`, or a [color_theme()] | `NULL` (no theme) |
#' | `ggdiagram.linewidth` | the line width of [ggdiagram()] plots | `0.5` |
#' | `ggdiagram.point_size` | the size of points in [ggdiagram()] plots | `1.5` |
#' | `ggdiagram.ink` | the color of lines, outlines, and text that are not given one | `"black"` |
#' | `ggdiagram.paper` | the background color of [ggdiagram()] plots | `NULL` (that of the theme) |
#' | `ggdiagram.fill` | the fill of shapes that are not given one | `NULL` (none) |
#' | `ggdiagram.gradient_space` | the color space that gradients are mixed in: `"oklab"`, `"oklch"`, `"lab"`, `"lch"`, or `"rgb"` | `"oklab"` |
#' | `ggdiagram.arrowhead` | the arrowhead: a two-column matrix, as [set_default_arrowhead()] takes | a deltoid |
#' | `ggdiagram.arrowhead_length` | the size of arrowheads: a number or a [grid::unit()], as [set_default_arrowhead_length()] takes | `7` |
#' | `ggdiagram.shrink_arrowheads` | whether arrows too short for their arrowheads get smaller ones (see [arrowhead_length()]) | `TRUE` |
#' | `ggdiagram.resect` | the gap between arrows and nodes in [ob_path_diagram()] and [ob_graph()], and between variances or covariances and their shapes, in points | `2` |
#' | `ggdiagram.residuals` | how [ob_path_diagram()] draws residuals: the name of a style, or a [residual_style()]. Multilevel models are drawn with `"error"` all the same. | `"variance"` |
#' | `ggdiagram.node_sep` | the `node_sep` of [ob_path_diagram()] | `0.4` |
#' | `ggdiagram.layer_sep` | the `layer_sep` of [ob_path_diagram()] | `2.55` |
#' | `ggdiagram.align_loadings` | the `align_loadings` of [ob_path_diagram()] | `TRUE` |
#' | `ggdiagram.signif` | the `signif` of [ob_path_diagram()] | `FALSE` |
#' | `ggdiagram.groups` | the `groups` of [ob_path_diagram()] | `"separate"` |
#' | `ggdiagram.decimals` | the number of decimals of estimates in [ob_path_diagram()], and of [round_probability()] | `2` |
#' | `ggdiagram.leading_zero` | whether standardized estimates, and [round_probability()], have a zero before the decimal point | `FALSE` |
#'
#' `ggdiagram.ink` and `ggdiagram.paper` are named as in ggplot2's themes, and
#' [ggdiagram()] gives them to its theme, so layers from ggplot2 follow them
#' too. For a dark slide, `options(ggdiagram.theme = "slate")` is enough, or
#' `options(ggdiagram.ink = "ivory", ggdiagram.paper = "navy")`. The options for path diagrams do not change those of
#' multilevel models, except for `decimals`.
#'
#' @name ggdiagram_options
#' @aliases ggdiagram-options
#' @seealso [choose_options()] to be asked about each option,
#'   [diagram_settings()] to list their values, [ggdiagram()], [set_default_arrowhead()], [residual_style()], and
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

is_one_number <- function(x, least) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x >= least
}

# Each option: its topic, what it sets, and for choose_options(), the choices to offer (R
# code, with a note on each) and what else can be typed; its default (a
# function, so that it is worked out when it is needed), a check of a value,
# and what the value must be, for the error
diagram_options <- list(
  font_family = list(
    topic = "Text and labels",
    about = "The font of ggdiagram() plots",
    choices = c('"sans"' = "", '"serif"' = "", '"mono"' = ""),
    typed = "the name of a font",
    default = \() "sans",
    check = \(x) rlang::is_string(x),
    must = "the name of a font"
  ),
  font_size = list(
    topic = "Text and labels",
    about = "The font size of ggdiagram() plots, in points",
    typed = "a number",
    default = \() 11,
    check = is_one_positive,
    must = "one positive number"
  ),
  short_label = list(
    topic = "Text and labels",
    about = "The most characters of a label that is level on its segment. Longer ones slope beside it",
    typed = "a number (0 to slope them all, Inf to keep them all level)",
    default = \() 5,
    check = \(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0,
    must = "one number of at least 0"
  ),
  theme = list(
    topic = "Lines and colors",
    about = "A color theme, which sets the colors that you do not choose yourself",
    choices = c(
      "NULL" = "no theme",
      '"temple"' = "cream, pale blue, and cherry red",
      '"gray"' = "for printing in black and white",
      '"ocean"' = "blues",
      '"warm"' = "earth tones on a cream page",
      '"slate"' = "light on dark, for slides"
    ),
    default = \() NULL,
    check = \(x) S7::S7_inherits(x, class_color_theme) || rlang::is_string(x, names(color_themes)),
    must = "the name of a theme or a {.fn color_theme}"
  ),
  linewidth = list(
    topic = "Lines and colors",
    about = "The line width of ggdiagram() plots",
    typed = "a number",
    default = \() 0.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  point_size = list(
    topic = "Lines and colors",
    about = "The size of points in ggdiagram() plots",
    typed = "a number",
    default = \() 1.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  ink = list(
    topic = "Lines and colors",
    about = "The color of lines, outlines, and text",
    choices = c('"black"' = "", '"gray30"' = ""),
    typed = "a color (e.g., navy or #333333)",
    default = \() "black",
    check = \(x) is_one_color(x),
    must = "one color"
  ),
  paper = list(
    topic = "Lines and colors",
    about = "The background color of ggdiagram() plots",
    choices = c("NULL" = "the background of the theme", '"white"' = ""),
    typed = "a color (e.g., ivory or #FFF2E8)",
    default = \() NULL,
    check = \(x) is_one_color(x),
    must = "one color"
  ),
  fill = list(
    topic = "Lines and colors",
    about = "The fill of shapes that are not given one",
    choices = c("NULL" = "no fill", '"white"' = ""),
    typed = "a color (e.g., ivory or #FFF2E8)",
    default = \() NULL,
    check = \(x) is_one_color(x),
    must = "one color"
  ),
  gradient_space = list(
    topic = "Lines and colors",
    about = "The color space that gradients are mixed in",
    choices = c('"oklab"' = "even steps", '"oklch"' = "even steps, through brighter colors", '"lab"' = "", '"lch"' = "", '"rgb"' = "often darker in the middle"),
    default = \() "oklab",
    check = \(x) rlang::is_string(x, c("oklab", "oklch", "lab", "lch", "rgb")),
    must = "{.val oklab}, {.val oklch}, {.val lab}, {.val lch}, or {.val rgb}"
  ),
  arrowhead = list(
    topic = "Arrows",
    about = "The arrowhead",
    choices = c(
      "NULL" = "ggdiagram's own",
      "ggarrow::arrow_head_wings(offset = 25)" = "swept-back wings",
      "ggarrow::arrow_head_wings(offset = 30, inset = 90)" = "a triangle",
      "arrowheadr::arrow_head_latex()" = "curved sides, as in LaTeX"
    ),
    default = \() the$arrow_head,
    check = \(x) {
      S7::S7_inherits(x, class_arrowhead) || (is.numeric(x) && is.matrix(x) && ncol(x) == 2)
    },
    must = "a 2-column numeric matrix"
  ),
  arrowhead_length = list(
    topic = "Arrows",
    about = "The size of arrowheads",
    typed = "a number",
    default = \() 7,
    check = \(x) if (grid::is.unit(x)) length(x) == 1 else is_one_positive(x),
    must = "one positive number or a {.cls unit}"
  ),
  shrink_arrowheads = list(
    topic = "Arrows",
    about = "Whether arrows too short for their arrowheads get smaller ones",
    choices = c("TRUE" = "", "FALSE" = "they are left out, with a warning"),
    default = \() TRUE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
  ),
  resect = list(
    topic = "Arrows",
    about = "The gap between arrows and nodes in path diagrams and graphs, and between variances or covariances and their shapes, in points",
    typed = "a number",
    default = \() 2,
    check = \(x) is_one_number(x, 0),
    must = "one number of at least 0"
  ),
  residuals = list(
    topic = "Path diagrams",
    about = "How ob_path_diagram() draws residuals",
    choices = c(
      '"variance"' = "a double-headed arrow with the variance",
      '"error"' = "an error node with a path",
      '"arrow"' = "a short arrow from the variance",
      '"lisrel"' = "a short arrow from a Greek letter",
      '"amos"' = "error nodes named e1, e2, ...",
      '"none"' = "no residuals or variances"
    ),
    default = \() "variance",
    check = \(x) {
      S7::S7_inherits(x, class_residual_style) || rlang::is_string(x, names(residual_styles))
    },
    must = "the name of a style or a {.fn residual_style}"
  ),
  node_sep = list(
    topic = "Path diagrams",
    about = "The gap between neighboring nodes in a layer of a path diagram",
    typed = "a number",
    default = \() 0.4,
    check = \(x) is_one_number(x, 0),
    must = "one number of at least 0"
  ),
  layer_sep = list(
    topic = "Path diagrams",
    about = "The gap between layers of a path diagram",
    typed = "a number",
    default = \() 2.55,
    check = \(x) is_one_number(x, 0),
    must = "one number of at least 0"
  ),
  align_loadings = list(
    topic = "Path diagrams",
    about = "Whether the labels of loadings in a path diagram are in a line",
    choices = c("TRUE" = "", "FALSE" = "each in the middle of its path"),
    default = \() TRUE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
  ),
  signif = list(
    topic = "Path diagrams",
    about = "Whether stars mark significant estimates in a path diagram (not in the sample)",
    choices = c("TRUE" = "* p < .05, ** p < .01, *** p < .001", "FALSE" = ""),
    default = \() FALSE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
  ),
  groups = list(
    topic = "Path diagrams",
    about = "How the path diagram of a model with several groups is drawn (not in the sample)",
    choices = c('"separate"' = "a diagram for each group", '"combined"' = "one diagram with the estimates of all groups"),
    default = \() "separate",
    check = \(x) rlang::is_string(x, c("separate", "combined")),
    must = "{.val separate} or {.val combined}"
  ),
  decimals = list(
    topic = "Numbers",
    about = "The number of decimals in path diagrams and round_probability()",
    typed = "a whole number",
    default = \() 2,
    check = \(x) is_one_number(x, 0) && x <= 15 && x == round(x),
    must = "a whole number from 0 to 15"
  ),
  leading_zero = list(
    topic = "Numbers",
    about = "Whether standardized estimates and probabilities have a zero before the decimal point",
    choices = c("FALSE" = ".50", "TRUE" = "0.50"),
    default = \() FALSE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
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
    return(option_default(name))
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

#' What an option is when it is not set: the color theme's color, or the
#' default
#' @keywords internal
#' @noRd
option_default <- function(name) {
  (if (name %in% themed_options) theme_part(name)) %||% diagram_options[[name]]$default()
}

# the options that a color theme gives values
themed_options <- c("ink", "paper", "fill")

# Defaults that depend on options ----

#' The color of lines when the user has set one (or a theme), or `NULL`
#' @keywords internal
#' @noRd
given_ink <- function() {
  if (is.null(getOption("ggdiagram.ink"))) theme_part("ink") else diagram_option("ink")
}

#' The user's ink, or a geom's default color, or black
#' @keywords internal
#' @noRd
ink_or <- function(color) {
  given_ink() %||% replace_na(color, "black")
}

#' The color of what is white because the page is (e.g., an intercept's node)
#' @keywords internal
#' @noRd
paper_color <- function() {
  diagram_option("paper") %||% "white"
}

#' A gray between the ink and the paper
#'
#' With black ink on white paper, `page_gray(75)` is `"gray75"`.
#' @param level the percent that is paper
#' @keywords internal
#' @noRd
page_gray <- function(level) {
  if (is.null(given_ink()) && is.null(diagram_option("paper"))) {
    return(paste0("gray", level))
  }
  mix <- grDevices::colorRamp(c(diagram_option("ink"), paper_color()))(level / 100)
  grDevices::rgb(mix, maxColorValue = 255)
}

#' A shape's style, above the fill that the option `ggdiagram.fill` sets
#'
#' A shape filled by the option has an outline, whatever its kind (ARG-2c).
#' @param style an `ob_style`
#' @keywords internal
#' @noRd
over_default_style <- function(style) {
  fill <- diagram_option("fill")
  if (is.null(fill)) {
    return(style)
  }
  ob_style(fill = fill, color = diagram_option("ink")) + style
}

# Settings now ----

#' Is an option's value its default?
#' @keywords internal
#' @noRd
is_default_option <- function(name, value = getOption(paste0("ggdiagram.", name))) {
  is.null(value) || isTRUE(all.equal(plain_option(value), plain_option(option_default(name))))
}

#' An arrowhead's matrix, or any other value as it is
#' @keywords internal
#' @noRd
plain_option <- function(value) {
  if (S7::S7_inherits(value, class_arrowhead)) value[[1]] else value
}

#' The code that makes an option's value, or `NA` if it cannot be told
#' @keywords internal
#' @noRd
option_code <- function(name, value) {
  value <- plain_option(value)
  if (S7::S7_inherits(value, class_color_theme)) {
    return(color_theme_code(value))
  }
  if (is.null(value) || (is.atomic(value) && length(value) == 1 && !grid::is.unit(value))) {
    return(paste(deparse(value), collapse = ""))
  }
  if (grid::is.unit(value) && length(value) == 1 && grid::unitType(value) != "sum") {
    return(paste0("grid::unit(", as.numeric(value), ", \"", grid::unitType(value), "\")"))
  }
  if (name == "arrowhead") {
    if (is_default_option(name, value)) {
      return("NULL")
    }
    for (code in setdiff(names(diagram_options$arrowhead$choices), "NULL")) {
      if (isTRUE(all.equal(eval_option(code), value))) {
        return(code)
      }
    }
  }
  NA_character_
}

#' The value of a choice, given as code in `diagram_options`
#' @keywords internal
#' @noRd
eval_option <- function(code) {
  eval(str2lang(code), baseenv())
}

#' List the options of ggdiagram and their values
#'
#' Shows what each option is set to now, and which differ from ggdiagram's
#' defaults. It helps when a diagram looks different on another computer or in
#' another session.
#' @returns a tibble with a row for each option: its name, its `value` and
#'   `default` (as code), and whether it is `changed`. A value that cannot be
#'   written as short code (e.g., an arrowhead that you drew) is `"(custom)"`.
#' @seealso [ggdiagram_options] for what each option does, and
#'   [choose_options()] to change them
#' @export
#' @examples
#' old <- options(ggdiagram.font_size = 14)
#' diagram_settings()
#' options(old)
diagram_settings <- function() {
  names <- names(diagram_options)
  code <- \(n, v) {
    x <- option_code(n, v)
    if (is.na(x)) "(custom)" else x
  }
  value <- lapply(names, \(n) {
    getOption(paste0("ggdiagram.", n)) %||% option_default(n)
  })
  tibble::tibble(
    option = paste0("ggdiagram.", names),
    value = purrr::map2_chr(names, value, code),
    default = purrr::map_chr(names, \(n) code(n, option_default(n))),
    changed = !purrr::map_lgl(names, is_default_option)
  )
}

# A guide to the options ----

#' Choose ggdiagram's options one at a time
#'
#' Asks about each option in the console: what it sets, its value now, and the
#' choices. A sample diagram shows the effect of each change. At the end, it
#' gives the code that sets what you chose, to put at the top of a script or
#' document.
#'
#' It first asks which topics to go through (text and labels, lines and colors,
#' arrows, path diagrams, or numbers). For each option, type the number of a choice, or a value where one is asked
#' for. Press Enter to keep the option as it is, or type `d` for ggdiagram's
#' default, or `q` to skip the rest.
#'
#' No file is changed. The choices last for the rest of the session only if
#' you say so at the end.
#' @param preview if `TRUE`, a sample diagram is drawn at the start and after
#'   each change
#' @returns the code, as a string, invisibly
#' @seealso [ggdiagram_options] for all the options, and [diagram_settings()]
#'   to list their values
#' @export
#' @examplesIf interactive()
#' choose_options()
choose_options <- function(preview = TRUE) {
  if (!rlang::is_interactive()) {
    cli::cli_abort(c(
      "{.fn choose_options} asks questions, so it needs an interactive session.",
      i = "The options are listed in {.help [?ggdiagram_options](ggdiagram::ggdiagram_options)}, and are set with {.fn options}."
    ))
  }
  names <- names(diagram_options)
  full <- paste0("ggdiagram.", names)
  before <- stats::setNames(lapply(full, getOption), full)
  apply_choices <- FALSE
  # the sample is drawn with the choices so far
  on.exit(if (!apply_choices) options(before))

  chosen <- names[option_topics() %in% ask_topics()]
  cat(
    "\nPress Enter to keep an option as it is. Type d for the default, or q to skip the rest.\n"
  )
  if (preview) {
    draw_options_sample()
  }
  for (i in seq_along(chosen)) {
    about <- diagram_options[[chosen[i]]]
    cat("\n", about$topic, ", ", i, " of ", length(chosen), ": ", about$about, "\n", sep = "")
    answer <- ask_option(chosen[i])
    if (identical(answer, "quit")) {
      break
    }
    if (is.list(answer)) {
      options(stats::setNames(answer, paste0("ggdiagram.", chosen[i])))
      if (preview) {
        draw_options_sample()
      }
    }
  }

  code <- options_code()
  cat("\n")
  if (!nzchar(code)) {
    cat("These are ggdiagram's defaults, so there is nothing to set.\n")
  } else {
    cat("Put this at the top of your script or document, after library(ggdiagram):\n\n")
    cat(code, "\n\n", sep = "")
    cat("(In an .Rprofile file, it would apply to every session, but only on your computer.)\n")
  }
  after <- stats::setNames(lapply(full, getOption), full)
  if (!identical(before, after)) {
    yes <- read_answer("Use these settings for the rest of this session? (y/n) ")
    apply_choices <- tolower(yes) %in% c("y", "yes")
    cat(if (apply_choices) "They are set for this session.\n" else "This session is as it was.\n")
  }
  invisible(code)
}

#' Read what is typed (a function of its own, so that tests can answer)
#' @keywords internal
#' @noRd
read_answer <- function(prompt) {
  # nocov start
  trimws(readline(prompt))
} # nocov end

#' The topic of each option
#' @keywords internal
#' @noRd
option_topics <- function() {
  vapply(diagram_options, \(o) o$topic, character(1))
}

#' Ask which topics to go through
#' @returns the names of the topics
#' @keywords internal
#' @noRd
ask_topics <- function() {
  topics <- unique(option_topics())
  counts <- table(option_topics())[topics]
  cat("The options are about:\n")
  cat(paste0("  ", seq_along(topics), ": ", topics, " (", counts, ")\n"), sep = "")
  repeat {
    answer <- read_answer("The numbers of those to go through (e.g., 1 3), or Enter for all: ")
    if (!nzchar(answer)) {
      return(topics)
    }
    numbers <- suppressWarnings(as.numeric(strsplit(answer, "[ ,]+")[[1]]))
    if (length(numbers) > 0 && all(numbers %in% seq_along(topics))) {
      return(topics[sort(unique(numbers))])
    }
    cat("Type numbers from the list, with spaces between them.\n")
  }
}

#' Ask about one option until the answer can be used
#' @returns `NULL` to keep the option, `"quit"`, or a list with its new value
#' @keywords internal
#' @noRd
ask_option <- function(name) {
  about <- diagram_options[[name]]
  now <- getOption(paste0("ggdiagram.", name)) %||% option_default(name)
  now_code <- option_code(name, now)
  default_code <- option_code(name, option_default(name))
  codes <- names(about$choices)
  if (length(codes) > 0) {
    notes <- unname(about$choices)
    marks <- vapply(seq_along(codes), \(i) {
      x <- c(notes[i], if (codes[i] == default_code) "default", if (codes[i] %in% now_code) "now")
      x <- x[nzchar(x)]
      if (length(x) > 0) paste0("  (", paste(x, collapse = "; "), ")") else ""
    }, character(1))
    cat(paste0("  ", seq_along(codes), ": ", codes, marks, "\n"), sep = "")
  }
  if (!(now_code %in% codes)) {
    cat("  Now: ", if (is.na(now_code)) "a value of your own" else now_code, sep = "")
    cat(if (identical(now_code, default_code)) " (the default)", "\n", sep = "")
  }
  can_type <- c(if (length(codes) > 0) "a number from the list", about$typed)
  prompt <- paste0(paste(can_type, collapse = ", or "), ": ")
  prompt <- paste0(toupper(substr(prompt, 1, 1)), substring(prompt, 2))
  repeat {
    answer <- gsub("^[\"']|[\"']$", "", read_answer(prompt))
    if (!nzchar(answer)) {
      return(NULL)
    }
    if (answer %in% c("q", "Q")) {
      return("quit")
    }
    if (answer %in% c("d", "D")) {
      return(list(NULL))
    }
    number <- suppressWarnings(as.numeric(answer))
    if (length(codes) > 0 && number %in% seq_along(codes)) {
      return(list(eval_option(codes[number])))
    }
    if (!is.null(about$typed)) {
      value <- if (is.numeric(about$default())) number else answer
      if (isTRUE(about$check(value)) && !(length(codes) > 0 && !is.na(number))) {
        return(list(value))
      }
    }
    cat("That cannot be used here. Try again, or press Enter to keep it as it is.\n")
  }
}

#' The code that sets the options that differ from their defaults
#' @keywords internal
#' @noRd
options_code <- function() {
  names <- names(diagram_options)
  names <- names[!vapply(names, is_default_option, logical(1))]
  if (length(names) == 0) {
    return("")
  }
  codes <- vapply(names, \(n) option_code(n, getOption(paste0("ggdiagram.", n))), character(1))
  known <- !is.na(codes)
  lines <- if (any(known)) {
    c(
      "options(",
      paste0("  ggdiagram.", names[known], " = ", codes[known], c(rep(",", sum(known) - 1), "")),
      ")"
    )
  }
  custom <- if (any(!known)) {
    paste0("# ggdiagram.", names[!known], " has a value of your own: add the code that made it")
  }
  paste(c(lines, custom), collapse = "\n")
}

#' A small diagram that shows what most of the options do
#' @keywords internal
#' @noRd
options_sample <- function() {
  model <- "F =~ .8*x1 + .7*x2 + .6*x3\nG =~ .7*x4 + .8*x5\nG ~ .5*F"
  dg <- ob_path_diagram(model)
  # a gradient and points, below the residuals
  y <- min(dg@observed@center@y) - 3.6
  x <- min(dg@observed@center@x)
  ends <- ob_point(x + c(0, 4.8), y)
  ggdiagram() +
    dg +
    ob_segment(ends[1], ends[2], gradient = c("#A41E35", "#2B748E"), linewidth = 2) +
    ob_point(x + c(6, 7.2, 8.4), y)
}

#' @keywords internal
#' @noRd
draw_options_sample <- function() {
  tryCatch(
    print(options_sample()),
    error = \(e) cat("The sample could not be drawn: ", conditionMessage(e), "\n", sep = "")
  )
}
