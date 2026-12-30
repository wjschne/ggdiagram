# Checks of the rules in dev/CONVENTIONS.md that can be checked by code.
# Each check collects every departure it finds and compares them with the
# known ones, which are listed under "Open inconsistencies" in
# dev/CONVENTIONS.md (by number). A new departure fails the check, and so
# does a known one that has been fixed, so that the list stays current.

ns <- asNamespace("ggdiagram")
exports <- sort(getNamespaceExports("ggdiagram"))

# The package's source, where it is available (devtools::test() runs from
# it; R CMD check does not)
source_root <- testthat::test_path("..", "..")
has_source <- dir.exists(file.path(source_root, "R")) &&
  file.exists(file.path(source_root, "DESCRIPTION"))

s7_classes <- Filter(
  \(n) inherits(get(n, envir = ns), "S7_class"),
  ls(ns, all.names = TRUE)
)

inherits_from <- function(k, parent) {
  while (inherits(k, "S7_class")) {
    if (identical(k@name, parent)) {
      return(TRUE)
    }
    k <- k@parent
  }
  FALSE
}

# Exported constructors of shapes (classes that have a style), presets
# included
shape_constructors <- Filter(
  \(n) {
    k <- get(n, envir = ns)
    inherits(k, "S7_class") && inherits_from(k, "has_style")
  },
  exports
)

# Style arguments: the properties of ob_style, except `n` and `angle`, which
# are also options of the geometry (ARG-1), and `id` (ARG-1, item 7)
style_args <- setdiff(names(ob_style@properties), c("n", "angle", "id"))

is_empty_default <- function(d) {
  any(vapply(
    list(
      quote(numeric(0)),
      quote(character(0)),
      quote(logical(0)),
      quote(list()),
      quote(S7::class_missing)
    ),
    \(e) identical(d, e),
    logical(1)
  ))
}

# CLASS-1 ----

test_that("CLASS-1: S7 classes belong to ggdiagram, and shapes are ob_<noun>", {
  expect_gt(length(s7_classes), 20)
  wrong_package <- Filter(
    \(n) !identical(get(n, envir = ns)@package, "ggdiagram"),
    s7_classes
  )
  expect_equal(wrong_package, character(0))
  expect_true(all(grepl("^ob_", shape_constructors)))
})

# ARG-1 ----

arg_order_departures <- function(n) {
  nm <- names(formals(get(n, envir = ns)))
  out <- character(0)
  add <- \(msg) out <<- c(out, paste0(n, ": ", msg))
  if (!"..." %in% nm) {
    add("has no `...`")
  } else if (utils::tail(nm, 1) != "...") {
    add("`...` is not last")
  }
  named <- setdiff(nm, "...")
  if (utils::tail(named, 1) != "id") {
    add("`id` is not the last named argument")
  }
  if (!"style" %in% named) {
    add("has no `style`")
    return(out)
  }
  i_style <- match("style", named)
  i_id <- match("id", named)
  if (!is.na(i_id) && i_id > i_style + 1) {
    between <- named[seq(i_style + 1, i_id - 1)]
    expected <- intersect(c("x", "y", "xend", "yend"), between)
    if (!identical(between, expected)) {
      add(paste0(
        "`style` is followed by `",
        paste(setdiff(between, expected), collapse = "`, `"),
        "`, not only by `x`, `y`, `xend`, and `yend`"
      ))
    }
  }
  # style arguments form one run just before `style` (`n` and `angle` may
  # be among them)
  core <- setdiff(named, c("n", "angle"))
  s <- which(core %in% style_args)
  if (
    length(s) > 0 &&
      (!identical(s, seq(min(s), max(s))) ||
        max(s) != match("style", core) - 1)
  ) {
    add("style arguments are not one run just before `style`")
  }
  if ("label" %in% named && length(s) > 0) {
    if (match("label", core) > min(s)) {
      add("`label` comes after style arguments")
    }
  }
  if (
    "label_sloped" %in% named &&
      match("label_sloped", named) != match("label", named) + 1
  ) {
    add("`label_sloped` does not follow `label`")
  }
  out
}

test_that("ARG-1: constructor arguments come in the standard order", {
  found <- unlist(lapply(shape_constructors, arg_order_departures))
  known <- character(0)
  expect_setequal(found, known)
})

# ARG-2 and ARG-3 (`id`) ----

default_departures <- function(n) {
  k <- get(n, envir = ns)
  f <- formals(k)
  # a preset (CLASS-7) may change its parent's defaults
  parent <- if (!identical(k@name, n)) formals(get(k@name, envir = ns))
  out <- character(0)
  for (a in intersect(names(f), style_args)) {
    d <- f[[a]]
    if (is_empty_default(d)) {
      next
    }
    # per shape (ARG-3), or a default that yields to a style (ARG-3a)
    if (a %in% c("arrow_head", "arrow_fins", "arrowhead_length")) {
      next
    }
    if (!is.null(parent) && !identical(parent[[a]], d)) {
      next
    }
    out <- c(
      out,
      paste0(n, ": `", a, "` defaults to `", paste(deparse(d), collapse = ""), "`")
    )
  }
  out
}

test_that("ARG-2: style arguments of constructors default to empty", {
  found <- unlist(lapply(shape_constructors, default_departures))
  known <- character(0)
  expect_setequal(found, known)
})

test_that("ARG-3: every constructor has `id = character(0)`", {
  wrong <- Filter(
    \(n) !identical(formals(get(n, envir = ns))$id, quote(character(0))),
    shape_constructors
  )
  expect_equal(wrong, character(0))
})

# DOC-3 and DOC-5 ----

rd_db <- if (has_source) {
  tools::Rd_db(dir = source_root)
} else {
  tools::Rd_db("ggdiagram")
}

rd_info <- lapply(rd_db, function(rd) {
  tags <- vapply(rd, \(x) attr(x, "Rd_tag"), character(1))
  text_of <- \(tag) unlist(lapply(rd[tags == tag], as.character))
  examples <- rd[tags == "\\examples"]
  list(
    name = text_of("\\name")[1],
    aliases = text_of("\\alias"),
    internal = "internal" %in% text_of("\\keyword"),
    has_examples = length(examples) > 0,
    examples = paste(unlist(lapply(examples, as.character)), collapse = "")
  )
})

# The help page of each exported object, except re-exports and internal pages
exported_pages <- local({
  pages <- lapply(exports, \(e) {
    Filter(\(i) e %in% i$aliases, rd_info)
  })
  names(pages) <- exports
  pages <- Filter(\(p) length(p) > 0, pages)
  pages <- lapply(pages, `[[`, 1)
  Filter(\(p) p$name != "reexports" && !p$internal, pages)
})

test_that("DOC-3: every exported help page has examples, without library()", {
  expect_gt(length(exported_pages), 50)
  pages <- unique(exported_pages)
  no_examples <- unique(vapply(
    Filter(\(p) !p$has_examples, pages),
    `[[`,
    character(1),
    "name"
  ))
  expect_equal(no_examples, character(0))
  with_library <- unique(vapply(
    Filter(\(p) grepl("\\b(library|require)\\(", p$examples), pages),
    `[[`,
    character(1),
    "name"
  ))
  expect_equal(with_library, character(0))
})

test_that("DOC-5: every exported function is listed in _pkgdown.yml", {
  skip_if_not(has_source, "needs the package source")
  yml <- readLines(file.path(source_root, "_pkgdown.yml"))
  listed <- trimws(sub("^\\s*-\\s*", "", grep("^\\s+- ", yml, value = TRUE)))
  unlisted <- names(Filter(
    \(p) !any(c(p$name, p$aliases) %in% listed),
    exported_pages
  ))
  expect_equal(unlisted, character(0))
})

# Lines of R code in the chunks of a Quarto document that are too wide, as
# file:line (width). Chunk options (`#|`) are not shown, so they may be wider.
wide_code_lines <- function(file, most = 80) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  fence <- grepl("^\\s*```", lines)
  starts <- fence & grepl("^\\s*```+\\s*(\\{r\\b|r\\s*$)", lines)
  # a chunk runs from its fence to the next one
  chunk <- cumsum(fence)
  in_code <- !fence & chunk %in% chunk[starts] & !grepl("^\\s*#\\|", lines)
  width <- nchar(lines, type = "width")
  wide <- which(in_code & width > most)
  sprintf("%s:%d (%d)", rep(basename(file), length(wide)), wide, width[wide])
}

test_that("DOC-7: code in the articles is no wider than 80 characters", {
  code <- strrep("x", 81)
  file <- withr::local_tempfile(
    lines = c(code, "```{r}", paste("#|", code), "x", code, "```", code),
    fileext = ".qmd"
  )
  expect_equal(wide_code_lines(file), paste0(basename(file), ":5 (81)"))

  articles <- file.path(source_root, "vignettes", "articles")
  skip_if_not(has_source && dir.exists(articles), "needs the articles")
  # names that begin with _ are the maintainer's scratch articles
  files <- c(
    file.path(source_root, "README.qmd"),
    list.files(articles, "^[^_].*\\.qmd$", full.names = TRUE)
  )
  expect_equal(unlist(lapply(files, wide_code_lines)), character(0))
})

# CODE-1, CODE-2, and ARG-5 ----

calls_in_source <- function(fun_names) {
  files <- list.files(file.path(source_root, "R"), "\\.R$", full.names = TRUE)
  unlist(lapply(files, \(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    hits <- pd[pd$token %in% c("SYMBOL_FUNCTION_CALL", "SPECIAL") &
      pd$text %in% fun_names, ]
    if (nrow(hits) == 0) {
      return(character(0))
    }
    paste0(basename(f), ":", hits$line1, " ", hits$text)
  }))
}

test_that("CODE-2: errors, warnings, and messages use cli, not base R", {
  skip_on_cran()
  skip_if_not(has_source, "needs the package source")
  expect_equal(calls_in_source(c("stop", "warning", "message")), character(0))
})

test_that("ARG-5: choices are matched with rlang::arg_match(), not match.arg()", {
  skip_on_cran()
  skip_if_not(has_source, "needs the package source")
  expect_equal(calls_in_source("match.arg"), character(0))
})

test_that("CODE-1: package code uses |>, not %>%", {
  skip_on_cran()
  skip_if_not(has_source, "needs the package source")
  expect_equal(calls_in_source("%>%"), character(0))
})

test_that("DOC-6: generic_classes() lists the classes a generic takes", {
  classes <- \(...) gsub("[]`[]", "", strsplit(generic_classes(...), ", ")[[1]])
  # its own methods and inherited ones, without the parent class or presets
  x <- classes("rotate")
  expect_true(all(c("ob_line", "ob_circle", "ob_cloud", "ob_star") %in% x))
  expect_false(any(c("centerpoint", "ob_latent", "ob_graph") %in% x))
  # the second argument
  expect_true("ob_line" %in% classes("place"))
  expect_false("ob_line" %in% classes("place", 2))
})
