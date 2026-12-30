# Label text ----

#' Label text as markdown reads it best
#'
#' Text that markdown reads as something the drawing packages have no way to
#' draw is escaped, so that it is drawn as typed (label_as_typed()). Code and
#' strikeout become spans, which they can (label_spans()).
#'
#' Two kinds of label that people write are shown with their asterisks and
#' tildes, because of the rules for where emphasis can begin and end:
#'
#' - `*&beta;*~0~`: an entity ends in a semicolon, which is punctuation, so
#'   the second asterisk does not end the italics. Entities that stand for
#'   letters become the letters. Others (e.g., `&lt;`) are left as they are.
#' - `x~*i*~` and `x^-1^`: a subscript or superscript that begins with
#'   punctuation just after a letter or number does not begin. These become
#'   `<sub>` and `<sup>`.
#' @keywords internal
#' @noRd
label_markdown <- function(text) {
  if (!is.character(text)) {
    return(text)
  }
  text <- label_as_typed(label_spans(text))
  if (!any(grepl("[&~^]", text))) {
    return(text)
  }
  entities <- unique(unlist(stringr::str_extract_all(
    text[!is.na(text)],
    "&([A-Za-z]+|#[0-9]{1,7}|#[xX][0-9A-Fa-f]{1,6});"
  )))
  for (e in entities) {
    text <- gsub(e, entity_letter(e), text, fixed = TRUE)
  }
  for (mark in c("~", "^")) {
    text <- gsub(
      paste0(
        "(?<=[\\p{L}\\p{N}])\\", mark,
        # punctuation, other than the marks themselves
        "((?![~^])[[:punct:]](?:[^\\s", if (mark == "^") "\\^" else "~", "]*[^\\s\\\\",
        if (mark == "^") "\\^" else "~", "])?)",
        "\\", mark, "(?!\\", mark, ")"
      ),
      if (mark == "~") "<sub>\\1</sub>" else "<sup>\\1</sup>",
      text,
      perl = TRUE
    )
  }
  text
}

#' Code and strikeout as spans
#'
#' gridtext and geomtextpath stop at the tags for these (`<code>`, `<del>`),
#' but draw spans. Code is in the device's monospaced font. Its marks become
#' entities, so that it is drawn as typed, and doing this twice is the same as
#' doing it once. gridtext draws struck text as any other, and strike_out()
#' adds the lines.
#' @keywords internal
#' @noRd
label_spans <- function(text) {
  i <- which(grepl("`|~~|<(code|kbd|tt|del|s|strike)\\b", text))
  if (length(i) == 0) {
    return(text)
  }
  x <- text[i]
  code <- "<span style=\"font-family:mono\">"
  # as many backticks after the code as before it
  at <- gregexpr("(?s)(?<![`\\\\])(`+)(?!`)(.+?)(?<!`)\\1(?!`)", x, perl = TRUE)
  regmatches(x, at) <- lapply(regmatches(x, at), \(m) {
    m <- gsub("^`+|`+$", "", m)
    # a space at each end is for code that begins or ends with a backtick
    m <- gsub("(?s)^ (.*\\S.*) $", "\\1", gsub("\n", " ", m), perl = TRUE)
    paste0(rep(code, length(m)), vapply(m, marks_as_entities, ""), rep("</span>", length(m)))
  })
  x <- gsub("<(code|kbd|tt)\\b[^>]*>", code, x, perl = TRUE)
  x <- gsub("<(del|s|strike)\\b[^>]*>", strikeout_span, x, perl = TRUE)
  x <- gsub("</(code|kbd|tt|del|s|strike)>", "</span>", x, perl = TRUE)
  # (struck text can end in a subscript: `~~x~1~~~`)
  text[i] <- gsub(
    "(?s)(?<![~\\\\])~~(?![~\\s])((?:~[^~\\s]+~|(?!~~).)*?(?:[^~\\s\\\\]|~[^~\\s]+~))~~(?!~)",
    paste0(strikeout_span, "\\1</span>"),
    x,
    perl = TRUE
  )
  text
}

strikeout_span <- "<span class=\"strikeout\">"

#' Punctuation as HTML entities, so that markdown leaves it alone, and back
#' @param x one string
#' @keywords internal
#' @noRd
marks_as_entities <- function(x) {
  each <- strsplit(x, "")[[1]]
  marks <- grepl("^[!-/:-@\\[-`{-~]$", each, perl = TRUE)
  each[marks] <- paste0("&#", vapply(each[marks], utf8ToInt, 1L), ";")
  paste(each, collapse = "")
}

#' @keywords internal
#' @noRd
entities_as_marks <- function(x) {
  # (a nonbreaking space from label_richtext())
  x <- gsub("\u00a0 ?", " ", x)
  at <- gregexpr("&#(3[3-9]|4[0-7]|5[89]|6[0-4]|9[1-6]|12[3-6]);", x)
  regmatches(x, at) <- lapply(regmatches(x, at), \(m) {
    vapply(as.integer(gsub("[^0-9]", "", m)), intToUtf8, "")
  })
  x
}

#' Escape what markdown reads as a list, heading, quotation, rule, table,
#' code block, or link
#'
#' gridtext and geomtextpath draw paragraphs with emphasis, but stop at the
#' tags of these. People write them as plain text: `"+"`, `"1. Consent"`,
#' `"# trials"`, `"> 5"`, `"***"`, `"www.temple.edu"`. Escaping text twice
#' is the same as escaping it once.
#' @keywords internal
#' @noRd
label_as_typed <- function(text) {
  i <- which(grepl("[-+*_=#>`~.)@:\t]|    ", text))
  if (length(i) == 0) {
    return(text)
  }
  x <- text[i]
  sub_all <- \(pattern, to) gsub(pattern, to, x, perl = TRUE)
  # an indent makes a block of code
  x <- sub_all("(?m)^(?: {4}| {0,3}\t)[ \t]*", "")
  # lines of marks alone: a rule, a line under a heading, and the line under
  # the head of a table. Each mark is escaped, or two hyphens become a dash
  for (pattern in c(
    "(?m)^ {0,3}([-_*])(?:[ \t]*\\1){2,}[ \t]*$",
    "(?m)(?<=\n) {0,3}(?:=+|-+)[ \t]*$",
    "(?m)(?<=\n)[ \t]*\\|?[ \t]*:?-+:?[ \t]*(?:\\|[ \t]*:?-*:?[ \t]*)+$"
  )) {
    at <- gregexpr(pattern, x, perl = TRUE)
    regmatches(x, at) <- lapply(regmatches(x, at), \(m) gsub("([-_*=])", "\\\\\\1", m))
  }
  # what begins a list, heading, quotation, block of code, or definition of a
  # link
  x <- sub_all("(?m)^( {0,3})([-+*]|#{1,6})(?=[ \t]|$)", "\\1\\\\\\2")
  x <- sub_all("(?m)^( {0,3})([0-9]{1,9})([.)])(?=[ \t]|$)", "\\1\\2\\\\\\3")
  x <- sub_all("(?m)^( {0,3})(>|```|~~~|\\[[^\\]\n]+\\]:)", "\\1\\\\\\2")
  # addresses, which become links, but not those of pictures
  address <- \(pattern) paste0("(?:<[^>]*>|\\]\\([^)]*\\))(*SKIP)(*FAIL)|", pattern)
  x <- sub_all(address("\\b(https?|ftp)://"), "\\1:\\\\//")
  x <- sub_all(address("\\b(www)\\.(?=\\w)"), "\\1\\\\.")
  # (an escaped @ still makes a link)
  x <- sub_all(address("(?<=[\\w.+-])@(?=[\\w-]+\\.)"), "<span>@</span>")
  text[i] <- x
  text
}

#' Label text as gridtext draws it best
#'
#' gridtext breaks lines at a nonbreaking space as at any other, but loses it
#' at either end of a piece of text (`*n*&nbsp;= 3`), where it looks for
#' ordinary spaces. So it gets those, as entities, which markdown keeps.
#'
#' A space with styled text on both sides (`**a** *b*`) is a piece of text of
#' its own, and gridtext draws it twice: before the piece, because it begins
#' with a space, and after, because it ends with one. So it becomes a piece
#' that only ends with one (`one_space`): gridtext drops its nonbreaking
#' space, but does not take it for a space at the beginning. Doing this twice
#' is the same as doing it once.
#' @keywords internal
#' @noRd
label_richtext <- function(text) {
  text <- label_markdown(text)
  if (!is.character(text)) {
    return(text)
  }
  text <- gsub(one_space, " ", text, fixed = TRUE)
  text <- gsub("&nbsp;|&#160;|&#[xX]0*[aA]0;|\u00a0", "&#32;", text)
  # between marks or tags, but not after an escaped mark or at the start of a
  # line
  gsub(
    "(?<=[^\\s\\\\][*_~^>])(?<!<br>|<br/>|<br />)(?:\n(?: |&#32;)*|(?: |&#32;)+)(?=[*_~^<][^\\s])",
    one_space,
    text,
    perl = TRUE
  )
}

one_space <- "<span>\u00a0 </span>"

#' The letter an HTML entity stands for, or the entity itself if it is not a
#' letter
#' @keywords internal
#' @noRd
entity_letter <- function(e) {
  name <- substr(e, 2, nchar(e) - 1)
  if (!startsWith(name, "#")) {
    # two of HTML's names differ from LaTeX's
    html <- c(greek_letters, sigmaf = "\u03c2", thetasym = "\u03d1", straightphi = "\u03d5")
    return(if (name %in% names(html)) html[[name]] else e)
  }
  code <- if (grepl("^#[xX]", name)) {
    strtoi(substring(name, 3), 16L)
  } else {
    as.integer(substring(name, 2))
  }
  if (is.na(code) || code == 0 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) {
    return(e)
  }
  letter <- intToUtf8(code)
  if (grepl("^\\p{L}$", letter, perl = TRUE)) letter else e
}
