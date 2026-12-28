# Formatting text and numbers ----

#' Numbers as text, as `as.character()` gives them but without scientific
#' notation where the digits can be written out ("100000", not "1e+05").
#' Anything but plain numbers is returned as it is.
#' @keywords internal
#' @noRd
plain_number <- function(x) {
  if (!is.numeric(x) || is.object(x)) {
    return(x)
  }
  out <- as.character(x)
  long <- grepl("e", out, fixed = TRUE) & abs(x) < 1e15 & abs(x) > 1e-10
  out[long] <- vapply(
    x[long],
    \(v) format(v, scientific = FALSE, digits = 15),
    character(1)
  )
  out
}

#' Create subscripts
#'
#' @param x text
#' @param subscript subscript
#' @param output Can be `markdown` (default) or `latex`
#'
#' @returns text
#' @export
#'
#' @examples
#' subscript("X", 1)
#' superscript("A", 2)
subscript <- function(
  x,
  subscript = seq_along(x),
  output = c("markdown", "latex")
) {
  output <- rlang::arg_match(output)
  x <- plain_number(x)
  subscript <- plain_number(subscript)
  if (output == "markdown") {
    paste0(x, "<sub>", subscript, "</sub>", recycle0 = TRUE)
  } else {
    paste0(x, "_{", subscript, "}", recycle0 = TRUE)
  }
}

#' Create superscript
#'
#' @param x string
#' @param superscript superscript
#' @param output Can be `markdown` (default) or `latex`
#'
#' @returns string
#' @rdname subscript
#' @export
superscript <- function(
  x,
  superscript = seq_along(x),
  output = c("markdown", "latex")
) {
  output <- rlang::arg_match(output)
  x <- plain_number(x)
  superscript <- plain_number(superscript)
  if (output == "markdown") {
    paste0(x, "<sup>", superscript, "</sup>", recycle0 = TRUE)
  } else {
    paste0(x, "^{", superscript, "}", recycle0 = TRUE)
  }
}


#' Replace names of Greek letters with Greek letters
#'
#' Names of Greek letters in text (e.g., `"eta_1"` or `"Sigma"`) become the
#' letters (\ifelse{latex}{\out{$\eta$\_1, $\Sigma$}}{\code{"η_1"}, \code{"Σ"}}). Lowercase names give lowercase
#' letters, and capitalized names capital letters. `varepsilon`,
#' `vartheta`, `varphi`, and `varsigma` give the variant forms, as in
#' LaTeX.
#'
#' A name is replaced only where it is not part of a longer word: it may
#' not follow a letter or be followed by a lowercase letter, with or without
#' an accent. So `"eta1"`,
#' `"eta_1"`, and `"etaX"` change, but the letters of `"Beta"` (other than
#' the whole name), `"Capitals"` (`pi`), and `"Stimulus"` (`mu`) do not, and
#' `"theta"` and `"epsilon"` are read whole, not as `"th"` and `"eta"` or
#' `"e"` and `"psilon"`.
#'
#' The function can be the `labels` of [ob_path_diagram()] (e.g.,
#' `ob_path_diagram(m, labels = replace_greek_text)`).
#' @param text character vector
#' @param italic if `TRUE`, each Greek letter is italicized with markdown
#'   (`*...*`), as [ob_label()] draws it. Most style guides (e.g., APA) set
#'   Greek letters upright, the default.
#' @returns a character vector the length of `text`
#' @seealso [subscript()] for subscripts, as in
#'   \ifelse{latex}{\out{$\eta_1$}}{\code{"η<sub>1</sub>"}}
#' @export
#' @examples
#' replace_greek_text(c("eta_1", "theta", "Sigma", "Capitals", "Stimulus"))
#' replace_greek_text("alpha + beta", italic = TRUE)
replace_greek_text <- function(text, italic = FALSE) {
  if (!is.character(text)) {
    cli::cli_abort(
      "{.arg text} must be a character vector, not {.obj_type_friendly {text}}."
    )
  }
  if (!rlang::is_bool(italic)) {
    cli::cli_abort(
      "{.arg italic} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {italic}}."
    )
  }
  greek <- greek_letters
  if (italic) {
    greek[] <- paste0("*", greek, "*")
  }
  # longest names first, so that "epsilon" is not read as "e" and "psilon"
  nms <- names(greek)[order(-nchar(names(greek)))]
  pattern <- paste0(
    "(?<![\\p{L}\\p{M}])(",
    paste(nms, collapse = "|"),
    ")(?!\\p{Ll})"
  )
  stringr::str_replace_all(text, pattern, \(m) unname(greek[m]))
}

#' Replace subscripts written with a separator by subscripts
#'
#' Names with a subscript written after a separator (e.g., `"x_1"`,
#' `"x_12"`, or `"y_ij"`) become subscripts (`"x<sub>1</sub>"`,
#' `"x<sub>12</sub>"`, `"y<sub>ij</sub>"`), made with [subscript()].
#'
#' A name is replaced only where it is one word of letters and digits, a
#' separator, and a subscript matching `pattern`, with no letter, digit, or
#' separator on either side. By default, a subscript is digits or one or two
#' letters, so `"reading_speed"`, `"grade_4_score"`, and `"x_1_2"` are left
#' alone. Text with no separator (e.g., `"x<sub>1</sub>"`) is left as it
#' is.
#'
#' The function can be the `labels` of [ob_path_diagram()], alone or after
#' [replace_greek_text()] (e.g.,
#' `labels = \(x) replace_subscript_text(replace_greek_text(x))`, which turns
#' `"eta_1"` into \ifelse{latex}{\out{$\eta_1$}}{\code{"η<sub>1</sub>"}}).
#' @param text character vector
#' @param sep the separator before a subscript
#' @param output Can be `markdown` (default) or `latex`, as in [subscript()]
#' @param pattern a regular expression the whole subscript must match (by
#'   default, digits or one or two letters). Use, e.g., `"[[:alnum:]]+"` for
#'   any letters and digits.
#' @returns a character vector the length of `text`
#' @export
#' @examples
#' replace_subscript_text(c("x_1", "x_12", "y_ij", "reading_speed"))
#' replace_subscript_text("y_1 = b_0 + b_1 * x_1")
#' replace_subscript_text("x.1", sep = ".", output = "latex")
replace_subscript_text <- function(
  text,
  sep = "_",
  output = c("markdown", "latex"),
  pattern = "[0-9]+|[A-Za-z]{1,2}"
) {
  if (!is.character(text)) {
    cli::cli_abort(
      "{.arg text} must be a character vector, not {.obj_type_friendly {text}}."
    )
  }
  if (!rlang::is_string(sep) || !nzchar(sep)) {
    cli::cli_abort(
      "{.arg sep} must be a single string of at least one character, not {.obj_type_friendly {sep}}."
    )
  }
  if (!rlang::is_string(pattern) || !nzchar(pattern)) {
    cli::cli_abort(
      "{.arg pattern} must be a single regular expression, not {.obj_type_friendly {pattern}}."
    )
  }
  output <- rlang::arg_match(output)
  s <- gsub("([][{}()+*^$|\\\\?.\\-])", "\\\\\\1", sep)
  edge <- paste0("[\\p{L}\\p{N}]|", s)
  regex <- paste0(
    "(?<!", edge, ")",
    "([\\p{L}\\p{N}]+)", s, "(", pattern, ")",
    "(?!", edge, ")"
  )
  # `pattern` may have groups of its own, so the name and the subscript are
  # split again at the separator
  stringr::str_replace_all(text, regex, \(m) {
    k <- regexpr(sep, m, fixed = TRUE)
    base <- substr(m, 1, k - 1)
    sub <- substr(m, k + nchar(sep), nchar(m))
    subscript(base, sub, output = output)
  })
}

#' Greek letters by name, lowercase and capital, with the variant forms
#' named as in LaTeX
#' @keywords internal
#' @noRd
greek_letters <- c(
  alpha = "\u03b1", beta = "\u03b2", gamma = "\u03b3", delta = "\u03b4",
  epsilon = "\u03b5", zeta = "\u03b6", eta = "\u03b7", theta = "\u03b8",
  iota = "\u03b9", kappa = "\u03ba", lambda = "\u03bb", mu = "\u03bc",
  nu = "\u03bd", xi = "\u03be", omicron = "\u03bf", pi = "\u03c0",
  rho = "\u03c1", sigma = "\u03c3", tau = "\u03c4", upsilon = "\u03c5",
  phi = "\u03c6", chi = "\u03c7", psi = "\u03c8", omega = "\u03c9",
  varepsilon = "\u03f5", vartheta = "\u03d1", varphi = "\u03d5",
  varsigma = "\u03c2",
  Alpha = "\u0391", Beta = "\u0392", Gamma = "\u0393", Delta = "\u0394",
  Epsilon = "\u0395", Zeta = "\u0396", Eta = "\u0397", Theta = "\u0398",
  Iota = "\u0399", Kappa = "\u039a", Lambda = "\u039b", Mu = "\u039c",
  Nu = "\u039d", Xi = "\u039e", Omicron = "\u039f", Pi = "\u03a0",
  Rho = "\u03a1", Sigma = "\u03a3", Tau = "\u03a4", Upsilon = "\u03a5",
  Phi = "\u03a6", Chi = "\u03a7", Psi = "\u03a8", Omega = "\u03a9"
)

#' Centering signed numbers
#'
#'
#' A wrapper function for the signs::signs function. It adds a space to the right side of numbers shown with a minus sign so that it appears as if the minus sign does not affect the number's centering. A negative number that rounds to 0 is shown without a minus sign, so it gets no space.
#' @param x a numeric vector
#' @param space a character to be added to negative numbers (defaults to a UTF-8 figure space)
#' @param encoding type of encoding (defaults to UTF-8)
#' @param ... parameters passed to signs:signs
#'
#' @returns a vector of numbers converted to characters (`NA` where `x` is missing)
#' @export
#' @examples
#' signs_centered(c(-2, -1, 0, 1, 2))
#' # In a ggplot axis, the numbers stay centered on their tick marks:
#' #   scale_x_continuous(labels = signs_centered)
#' # The minus sign and figure space need a graphics device that supports
#' # Unicode (e.g., ragg::agg_png() or svg()); pdf() does not.
signs_centered <- function(x, space = NULL, encoding = "UTF-8", ...) {
  if (is.null(space)) {
    space <- "\u2007"
  }
  if (is.logical(x) && all(is.na(x))) {
    storage.mode(x) <- "double"
  }
  x_new <- signs::signs(x, ...)
  minus <- !is.na(x) & x < 0 & grepl("[-\u2212]", x_new)
  x_new <- paste0(x_new, ifelse(minus, space, ""), recycle0 = TRUE)
  x_new[is.na(x)] <- NA_character_
  Encoding(x_new) <- encoding
  x_new
}

#' Probability rounding
#'
#' Rounds to an increment (`accuracy`) or to significant digits (`digits`), removing leading zeros.
#'
#' With `digits`, a probability near 0 shows that many significant digits (`.012` and `.010` with `digits = 2`), and one above .99 shows enough decimals to tell it from 1 (`.992` and `.9997`). Values beyond 1 or \eqn{-1} (e.g., some standardized loadings) show `digits` decimals (`1.05`).
#'
#' @param p numeric vector (or matrix) of probabilities, or other values that are mostly between \eqn{-1} and 1 (e.g., correlations)
#' @param accuracy smallest increment, used if `digits` is `NULL`
#' @param digits significant digits, a whole number of at least 1
#' @param max_digits maximum rounding digits
#' @param remove_leading_zero remove leading zero
#' @param round_zero_one round 0 and 1
#' @param phantom_text invisible text inserted on the right
#' @param phantom_color color of phantom text
#' @returns a character vector. Missing values are `NA`, or `""` if `digits` is given.
#' @export
#' @examples
#' round_probability(c(0, 0.0012, 0.012, 0.12, 0.99, 0.992, 0.9997, 1), digits = 2)
round_probability <- function(
  p,
  accuracy = 10^-diagram_option("decimals"),
  digits = NULL,
  max_digits = NULL,
  remove_leading_zero = !diagram_option("leading_zero"),
  round_zero_one = TRUE,
  phantom_text = NULL,
  phantom_color = NULL
) {
  if (is.logical(p) && all(is.na(p))) {
    storage.mode(p) <- "double"
  }
  if (!is.null(p) && !is.numeric(p)) {
    cli::cli_abort(
      "{.arg p} must be numeric, not {.obj_type_friendly {p}}."
    )
  }
  if (is.null(digits)) {
    l <- scales::number(p, accuracy = accuracy)
  } else {
    if (!rlang::is_integerish(digits, finite = TRUE) || any(digits < 1)) {
      cli::cli_abort(
        "{.arg digits} must be a whole number of at least 1."
      )
    }
    l <- purrr::map2_chr(p, digits, format_significant)
  }
  if (remove_leading_zero) {
    # a 0 with nothing after it stays
    l <- sub("^(-?)0(?=[^0-9])", "\\1", l, perl = TRUE)
  }
  if (round_zero_one) {
    l[p == 0] <- "0"
    l[p == 1] <- "1"
    l[p == -1] <- "-1"
  }
  if (!is.null(max_digits)) {
    if (round_zero_one) {
      l[round(p, digits = max_digits) == 0] <- "0"
      l[round(p, digits = max_digits) == 1] <- "1"
      l[round(p, digits = max_digits) == -1] <- "-1"
    } else {
      zeros <- strrep("0", max_digits)
      point <- if (max_digits > 0) "." else ""
      zero <- paste0(if (max_digits == 0 || !remove_leading_zero) "0", point, zeros)
      l[round(p, digits = max_digits) == 0] <- zero
      l[round(p, digits = max_digits) == 1] <- paste0("1", point, zeros)
      l[round(p, digits = max_digits) == -1] <- paste0("-1", point, zeros)
    }
  }
  l <- sub(pattern = "-", replacement = "\u2212", x = l)
  if (!is.null(phantom_text)) {
    plain <- l
    phantom_text <- paste0(
      ifelse(p < 0, "\u2212", ""),
      phantom_text
    )
    if (is.null(phantom_color)) {
      phantom_color <- "white"
    }
    l <- paste0(
      l,
      "<span style='color: ",
      phantom_color,
      "'>",
      phantom_text,
      "</span>"
    )
    # missing values take no phantom text
    l[is.na(p)] <- plain[is.na(p)]
  }

  Encoding(l) <- "UTF-8"
  dim(l) <- dim(p)
  l
}


#' One number with the significant digits of `round_probability()`
#' @keywords internal
#' @noRd
format_significant <- function(p, digits) {
  if (is.na(p)) {
    return("")
  }
  size <- abs(p)
  if (is.infinite(p)) {
    return(if (p > 0) "Inf" else "-Inf")
  }
  decimals <- if (size == 0 || size >= 1) {
    digits
  } else if (size > 0.99) {
    # The digits of 1 - p, whose floating-point noise is rounded away so that
    # .9999 is treated like .9998
    d <- digits - 2 - floor(log10(signif(1 - size, 8)) + 1e-9)
    # with one digit, .996 would round to 1.00
    if (round(size, d) == 1) d + 1 else d
  } else {
    # the exponent after rounding, so that .0996 is .10, not .100
    exponent <- as.numeric(sub(".*e", "", sprintf("%.*e", as.integer(digits) - 1L, size)))
    if (exponent == 0) digits else digits - 1 - exponent
  }
  formatC(if (size == 0) 0 else p, digits = decimals, format = "f")
}


#' @keywords internal
#' @noRd
.simpleCap <- function(x) {
  s <- strsplit(x, " ")[[1]]
  paste(toupper(substring(s, 1, 1)), substring(s, 2), sep = "", collapse = " ")
}


# Ranges and cycles of values ----

#' @keywords internal
#' @noRd
.between <- function(x, lb, ub) {
  b <- cbind(lb = lb, ub = ub)
  ub <- apply(b, 1, max)
  lb <- apply(b, 1, min)
  (x >= lb) & (x <= ub)
}


#' Finds the "previous" (lag) or "next" (lead) values in a vector or object with values at the end of the vector recycled to the beginning.
#'
#' @param x A vector or ggdiagram object
#' @param n Positive integer of length 1, giving the number of positions to lag or lead by
#'
#' @returns A vector with the same type and size as x but with elements shifted and cycled by n.
#' @export
#'
#' @examples
#' lead_cycle(1:5)
#' lead_cycle(1:5, 2)
#' lag_cycle(1:5)
#' lag_cycle(1:5, 2)
lead_cycle <- function(x, n = 1L) {
  k <- length(x)
  if (k < 2L) {
    return(x)
  }

  ni <- as.integer(n)

  if (!((ni == n) && ni > 0L && ni < k)) {
    cli::cli_abort(
      "{.arg n} must be a positive integer less than the length of {.arg x} ({k})."
    )
  }

  x[c(seq(ni + 1, k), seq(1, ni))]
}

#' @rdname lead_cycle
#' @export
lag_cycle <- function(x, n = 1L) {
  k <- length(x)
  if (k < 2) {
    return(x)
  }

  ni <- as.integer(n)

  if (!((ni == n) && ni > 0 && ni < k)) {
    cli::cli_abort(
      "{.arg n} must be a positive integer less than the length of {.arg x} ({k})."
    )
  }
  x[c(seq(k - ni + 1, k), seq(1, k - ni))]
}
