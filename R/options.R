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

# Each option: what it sets, and for choose_options(), the choices to offer (R
# code, with a note on each) and what else can be typed; its default (a
# function, so that it is worked out when it is needed), a check of a value,
# and what the value must be, for the error
diagram_options <- list(
  font_family = list(
    about = "The font of ggdiagram() plots",
    choices = c('"sans"' = "", '"serif"' = "", '"mono"' = ""),
    typed = "the name of a font",
    default = \() "sans",
    check = \(x) rlang::is_string(x),
    must = "the name of a font"
  ),
  font_size = list(
    about = "The font size of ggdiagram() plots, in points",
    typed = "a number",
    default = \() 11,
    check = is_one_positive,
    must = "one positive number"
  ),
  linewidth = list(
    about = "The line width of ggdiagram() plots",
    typed = "a number",
    default = \() 0.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  point_size = list(
    about = "The size of points in ggdiagram() plots",
    typed = "a number",
    default = \() 1.5,
    check = is_one_positive,
    must = "one positive number"
  ),
  paper = list(
    about = "The background color of ggdiagram() plots",
    choices = c("NULL" = "the background of the theme", '"white"' = ""),
    typed = "a color (e.g., ivory or #FFF2E8)",
    default = \() NULL,
    check = \(x) is_one_color(x),
    must = "one color"
  ),
  arrowhead = list(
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
    about = "The size of arrowheads",
    typed = "a number",
    default = \() 7,
    check = \(x) if (grid::is.unit(x)) length(x) == 1 else is_one_positive(x),
    must = "one positive number or a {.cls unit}"
  ),
  shrink_arrowheads = list(
    about = "Whether arrows too short for their arrowheads get smaller ones",
    choices = c("TRUE" = "", "FALSE" = "they are left out, with a warning"),
    default = \() TRUE,
    check = \(x) rlang::is_bool(x),
    must = "{.code TRUE} or {.code FALSE}"
  ),
  gradient_space = list(
    about = "The color space that gradients are mixed in",
    choices = c('"oklab"' = "even steps", '"oklch"' = "even steps, through brighter colors", '"lab"' = "", '"lch"' = "", '"rgb"' = "often darker in the middle"),
    default = \() "oklab",
    check = \(x) rlang::is_string(x, c("oklab", "oklch", "lab", "lch", "rgb")),
    must = "{.val oklab}, {.val oklch}, {.val lab}, {.val lch}, or {.val rgb}"
  ),
  residuals = list(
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

# Settings now ----

#' Is an option's value its default?
#' @keywords internal
#' @noRd
is_default_option <- function(name, value = getOption(paste0("ggdiagram.", name))) {
  is.null(value) || isTRUE(all.equal(plain_option(value), plain_option(diagram_options[[name]]$default())))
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
    getOption(paste0("ggdiagram.", n)) %||% diagram_options[[n]]$default()
  })
  tibble::tibble(
    option = paste0("ggdiagram.", names),
    value = purrr::map2_chr(names, value, code),
    default = purrr::map_chr(names, \(n) code(n, diagram_options[[n]]$default())),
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
#' For each option, type the number of a choice, or a value where one is asked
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

  cat(
    "Press Enter to keep an option as it is. Type d for the default, or q to skip the rest.\n"
  )
  if (preview) {
    draw_options_sample()
  }
  for (i in seq_along(names)) {
    cat("\n", i, " of ", length(names), ": ", diagram_options[[i]]$about, "\n", sep = "")
    answer <- ask_option(names[i])
    if (identical(answer, "quit")) {
      break
    }
    if (is.list(answer)) {
      options(stats::setNames(answer, full[i]))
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

#' Ask about one option until the answer can be used
#' @returns `NULL` to keep the option, `"quit"`, or a list with its new value
#' @keywords internal
#' @noRd
ask_option <- function(name) {
  about <- diagram_options[[name]]
  now <- getOption(paste0("ggdiagram.", name)) %||% about$default()
  now_code <- option_code(name, now)
  default_code <- option_code(name, about$default())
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
