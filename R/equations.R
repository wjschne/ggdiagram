#' ob_latex class
#'
#' make a latex equation
#'
#' @section Marked terms:
#' Terms written as `\eqmark[color]{name}{term}` in `tex` can be labeled or
#' pointed to, as the LaTeX package annotate-equations does. `color` is
#' optional: an R color (e.g., `red` or `#A41E35`) or an xcolor name. The
#' term keeps the math style where it stands (e.g., in the numerator of a
#' displayed fraction), and `\eqmark` also works outside math (with
#' `math_mode = FALSE`). Each `name` should be unique among the equations of
#' one `ob_latex`. After the equation is made, `@marks` gives a rectangle
#' around each marked term (with `name` as its `id`), so that labels can be
#' placed beside it and connected to it, e.g., with
#' `connect(p, eq@marks["err"]@north)` from a point `p` beside a label. The rectangles follow the
#' equation when it is moved, resized, or turned. Marks need the LaTeX
#' package zref (included in TinyTeX).
#' @param tex LaTeX equation. Terms may be marked with
#'   `\eqmark[color]{name}{term}` (see Marked terms).
#' @param center An [ob_point]
#' @param width width (specify width or height but not both)
#' @param height height (specify width or height but not both)
#' @param hjust horizontal adjustment. 0 means left justified, 1 means right justified, 0.5 means centered
#' @prop rectangle gets or sets rectangle that contains the image. *Settable.*
#' @param aspect_ratio alters the aspect ratio of the image
#' @param color set color of equation text
#' @param fill set color of background rectangle
#' @param density image quality (dots per inch)
#' @param latex_packages load latex packages
#' @param preamble additional latex commands to load in preamble
#' @prop image raster bitmap. *Settable.*
#' @prop marks an [ob_rectangle] around each term marked with `\eqmark`
#'   (with its name as `id`), in diagram coordinates, turned with the
#'   equation; `NULL` when no term is marked
#' @prop mark_boxes a data frame of the marked terms, as LaTeX placed them:
#'   `equation` (which equation of the object), `id` (the name), and `x`,
#'   `y`, `width`, and `height` of each term's box, as fractions of its
#'   equation's image from the lower-left corner. `@marks` is computed from
#'   it.
#' @param border border space (in points) around image
#' @param family font family (installed on system) of plain text. If not
#'   given, Arial where it is installed, and LaTeX's default font elsewhere
#'   (e.g., on Linux without Arial).
#' @param math_mode include dollar signs automatically. Set to `FALSE` when the latex command is not in math mode
#' @param filename bare file name without extension (e.g., `myequation`)
#' @param force_recompile Will re-run xelatex even if .pdf file exists already
#' @param delete_files Delete .tex and .pdf files after image is generated.
#' @inherit ob_style params
#' @export
#' @returns ob_latex object
#' @examples
#' \donttest{
#' # Needs LaTeX (e.g., from tinytex::install_tinytex()). ob_latex() writes
#' # files to the working directory, so use a temporary one.
#' if (tinytex::is_tinytex() || nzchar(Sys.which("xelatex"))) {
#'   old <- setwd(tempdir())
#'   # an equation with a marked term
#'   eq <- ob_latex("X = T + \\eqmark[red]{err}{E}", width = 2)
#'   setwd(old)
#'   # the term is labeled below, and the label is connected to its box
#'   err <- eq@marks["err"]
#'   lb <- ob_label("Error", center = err@south + ob_point(0, -0.6), color = "red")
#'   ggdiagram() +
#'     eq +
#'     lb +
#'     connect(lb, err@south, color = "red", resect = 1)
#' }
#' }
#' @template properties
ob_latex <- S7::new_class(
  name = "ob_latex",
  package = "ggdiagram",
  properties = list(
    tex = S7::class_character,
    center = ob_point,
    width = S7::class_numeric,
    height = S7::class_numeric,
    hjust = S7::class_numeric,
    vjust = S7::class_numeric,
    angle = ob_angle_or_character,
    rectangle = S7::new_property(
      getter = function(self) {
        cc <- rotate(
          ob_point(
            (self@hjust - 0.5) * -1 * self@width,
            (self@vjust - 0.5) * -1 * self@height
          ),
          self@angle
        ) +
          self@center
        ob_rectangle(
          fill = NA,
          cc,
          width = self@width,
          height = self@height,
          angle = self@angle
        )
      },
      setter = function(self, value) {
        if (!S7::S7_inherits(value, ob_rectangle)) {
          cli::cli_abort(
            "{.arg rectangle} must be an {.cls ob_rectangle} object, not {.obj_type_friendly {value}}.",
            call = NULL
          )
        }
        self@center <- value@center
        self@width <- value@width
        self@height <- value@height
        self@angle <- value@angle
        self
      }
    ),
    aspect_ratio = S7::new_property(S7::class_numeric, default = 1),
    border = S7::class_numeric,
    family = S7::class_character,
    math_mode = S7::new_property(S7::class_logical, default = TRUE),
    filename = S7::class_character,
    color = class_color_or_character,
    fill = class_color_or_character,
    density = S7::new_property(S7::class_numeric, default = 300),
    latex_packages = S7::class_character,
    preamble = S7::class_character,
    force_recompile = S7::new_property(
      class = S7::class_logical,
      default = TRUE
    ),
    delete_files = S7::new_property(S7::class_logical, default = TRUE),
    image = S7::class_list,
    mark_boxes = S7::new_property(
      S7::class_data.frame,
      default = quote(latex_no_marks())
    ),
    marks = S7::new_property(getter = function(self) {
      latex_marks(self)
    }),
    place = pr_place
  ),
  constructor = function(
    tex = character(0),
    center = ob_point(0, 0),
    width = numeric(0),
    height = numeric(0),
    hjust = 0.5,
    vjust = 0.5,
    angle = 0,
    aspect_ratio = 1,
    border = numeric(0),
    family = character(0),
    math_mode = TRUE,
    filename = character(0),
    color = given_ink() %||% character(0),
    fill = paper_color(),
    density = 300,
    latex_packages = character(0),
    preamble = character(0),
    force_recompile = TRUE,
    delete_files = TRUE,
    id = character(0)
  ) {
    if (!S7::S7_inherits(angle, ob_angle)) {
      angle <- degree(angle)
    }

    # Make color in latex
    latex_color <- ""
    if (length(color) > 0) {
      latex_color <- class_color(color)@tex
    }

    # Add latex packages
    lp <- ""
    if (length(latex_packages)) {
      lp <- paste0("\\usepackage{", latex_packages, "}\n", collapse = "")
    }

    fill_tex <- ""
    if (length(fill) > 0) {
      if (S7::S7_inherits(fill, class_color)) {
        latex_fill <- c(fill)
      } else {
        latex_fill <- c(class_color(fill))
      }

      mybackground <- paste0(
        "\n\\definecolor{mybackground}{HTML}{",
        substr(latex_fill, start = 2, stop = 7),
        "}\n"
      )

      fill_tex <- paste0(
        mybackground,
        r"(\newsavebox\pagecolorbox
\savebox\pagecolorbox{%
  \makebox[0pt]{\raisebox{-\paperheight}[0pt][0pt]{%
    \textcolor{mybackground}{\rule{2\paperwidth}{\paperheight}}}}}
\AtBeginDvi{\box\pagecolorbox})"
      )
    }

    fill_tex[is.na(fill)] <- ""

    txt_border <- "border=1pt"
    if (length(border) > 1) {
      txt_border <- paste0(
        "border={",
        paste0(border, "pt", collapse = " "),
        "}"
      )
    }

    # A family that is given must be installed. Without one, Arial is used
    # where it is installed (Windows and macOS), and LaTeX's own font
    # elsewhere (e.g., Linux), rather than failing.
    txt_family <- if (length(family) > 0) {
      paste0("\\setmainfont{", family, "}")
    } else {
      "\\IfFontExistsTF{Arial}{\\setmainfont{Arial}}{}"
    }

    # terms marked with \eqmark{}: their colors defined, and the commands
    # that record where they are, only where they are used
    marked <- latex_mark_colors(tex)
    tex_marked <- marked$tex
    mark_tex <- ifelse(
      grepl("\\eqmark", tex_marked, fixed = TRUE),
      paste0(latex_mark_preamble, "\n", marked$colors),
      ""
    )

    txt <- paste0(
      "\\documentclass[",
      txt_border,
      "]{standalone}\n\\usepackage{amsmath}\n\\usepackage{xcolor}\n",
      "\\usepackage{fontspec}\n",
      txt_family,
      "\n",
      lp,
      "\n",
      mark_tex,
      "\n",
      preamble,
      "\n",
      fill_tex,
      "\n\\begin{document}\n",
      latex_color,
      ifelse(math_mode, "$", ""),
      tex_marked,
      ifelse(math_mode, "$", ""),
      "\n\\end{document}"
    )

    if (length(filename) == 0) {
      filename <- janitor::make_clean_names(tex) # nocov
    }

    filename <- basename(filename)

    by_wh <- ifelse(length(width) > 0 || length(height) == 0, "width", "height")

    img_size <- ifelse(
      by_wh == "width",
      ifelse(length(width) > 0, width, 1),
      height
    )

    d <- tibble::tibble(
      tx = txt,
      fn = filename,
      imgsz = img_size,
      center = unbind(center),
      theta = angle@degree,
      hj = hjust,
      vj = vjust,
      mk = grepl("\\eqmark", tex_marked, fixed = TRUE)
    )
    n <- nrow(d)

    image <- purrr::pmap_df(d, \(tx, fn, imgsz, center, theta, hj, vj, mk) {
      f_pdf <- paste0(fn, ".pdf")
      f_tex <- paste0(fn, ".tex")
      f_aux <- paste0(fn, ".aux")
      f_log <- paste0(fn, ".log")
      # marks are read from the .aux file, which tinytex deletes unless
      # told not to
      if (force_recompile || !file.exists(f_pdf) || (mk && !file.exists(f_aux))) {
        cat(tx, file = f_tex)
        if (tinytex::is_tinytex()) {
          old_clean <- options(tinytex.clean = !mk)
          try(tinytex::xelatex(f_tex)) # nocov
          options(old_clean)
        } else {
          try(system2("xelatex", c("-interaction=nonstopmode", f_tex))) # nocov
        }
      }
      if (!file.exists(f_pdf)) {
        latex_fail(f_tex, f_pdf, f_log)
      }

      ps <- pdftools::pdf_pagesize(f_pdf)
      if (by_wh == "width") {
        img_width <- imgsz
        img_height <- img_width * ps$height / (ps$width * aspect_ratio)
      } else {
        img_height <- imgsz
        img_width <- aspect_ratio * img_height * ps$width / (ps$height)
      }

      i <- magick::image_read_pdf(f_pdf, density = density)
      i <- magick::image_raster(i, tidy = FALSE)
      boxes <- if (mk) latex_read_marks(f_aux, ps) else latex_no_marks()

      if (delete_files) {
        if (file.exists(f_pdf)) {
          file.remove(f_pdf)
        }
        if (file.exists(f_tex)) {
          file.remove(f_tex)
        }
        if (file.exists(f_log)) {
          file.remove(f_log)
        }
        if (file.exists(f_aux)) {
          file.remove(f_aux)
        }

      }

      tibble::tibble(
        image = list(i),
        marks = list(boxes),
        width = img_width,
        height = img_height,
        angle = theta,
        hjust = hj,
        vjust = vj
      )
    })

    S7::new_object(
      S7::S7_object(),
      tex = d$tx,
      center = bind(d$center),
      width = image$width,
      height = image$height,
      hjust = image$hjust,
      vjust = image$vjust,
      angle = degree(image$angle),
      aspect_ratio = aspect_ratio,
      border = border,
      family = family,
      filename = filename,
      color = as.character(color),
      fill = as.character(fill),
      density = density,
      latex_packages = latex_packages,
      preamble = preamble,
      force_recompile = force_recompile,
      delete_files = delete_files,
      image = image$image,
      mark_boxes = latex_bind_marks(image$marks),
      math_mode = math_mode,
      id = id
    )
  }
)


S7::method(as.geom, ob_latex) <- function(x, ...) {
  purrr::pmap(
    list(
      x@image,
      x@width,
      x@height,
      unbind(x@center),
      unbind(x@angle),
      x@hjust,
      x@vjust,
      x@fill
    ),
    \(i, width, height, center, angle, hjust, vjust, fill) {
      cc <- rotate(
        ob_point((hjust - 0.5) * -1 * width, (vjust - 0.5) * -1 * height),
        angle
      ) +
        center

      bb <- ob_rectangle(
        fill = NA,
        cc,
        width = width,
        height = height,
        angle = angle
      )@bounding_box

      if (round(angle@degree, 10) != 0) {
        i <- magick::image_read(i) |>
          magick::image_background("#FFFFFF00") |>
          magick::image_rotate(-angle@degree) |>
          magick::image_raster(tidy = FALSE)
      }

      # annotation_raster() does not train the scales, so a blank layer at
      # the image's corners keeps the whole image inside the plot's limits
      list(
        ggplot2::annotation_raster(
          i,
          interpolate = TRUE,
          xmin = bb@west@x,
          xmax = bb@east@x,
          ymin = bb@south@y,
          ymax = bb@north@y
        ),
        ggplot2::geom_blank(
          data = data.frame(
            x = c(bb@west@x, bb@east@x),
            y = c(bb@south@y, bb@north@y)
          ),
          mapping = ggplot2::aes(x = .data$x, y = .data$y),
          inherit.aes = FALSE
        )
      )
    }
  )
}

S7::method(`+`, list(class_gg, ob_latex)) <- function(e1, e2) {
  add_as_geom(e1, e2) # nocov
}


S7::method(update_ggplot, list(ob_latex, class_ggplot)) <-
  function(object, plot, ...) {
    add_as_geom(plot, object) # nocov
  }

S7::method(place, list(ob_latex, centerpoint)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  r1 <- x@rectangle
  x@rectangle <- place(r1, from, where, sep)
  x
}

S7::method(place, list(ob_latex, ob_polygon)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  x@rectangle <- place(x@rectangle, from, where, sep)
  x
}

S7::method(place, list(ob_latex, ob_point)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  r1 <- x@rectangle
  x@rectangle <- place(r1, from, where, sep)
  x
}

#' Stop when xelatex made no PDF, quoting LaTeX's first error from the log
#' @keywords internal
#' @noRd
latex_fail <- function(f_tex, f_pdf, f_log) {
  why <- character(0)
  if (file.exists(f_log)) {
    l <- readLines(f_log, warn = FALSE)
    first <- grep("^! ", l)[1]
    if (!is.na(first)) {
      # the error line and the lines that continue it, up to a blank line
      rest <- l[seq(first, min(first + 6, length(l)))]
      end <- which(!nzchar(trimws(rest)))[1]
      if (!is.na(end)) {
        rest <- rest[seq_len(end - 1)]
      }
      why <- trimws(sub("^(! |\\([a-z]+\\))", "", rest))
      why <- paste(why[nzchar(why)], collapse = " ")
    }
  }
  cli::cli_abort(
    c(
      "LaTeX did not make {.file {f_pdf}} from {.file {f_tex}}.",
      if (length(why) > 0) c(x = "{why}"),
      i = if (file.exists(f_log)) "See {.file {f_log}} for LaTeX's messages.",
      i = "A {.arg family} must be the name of a font installed on this system."
    ),
    call = NULL
  )
}

# Marked terms ----

#' LaTeX commands for `\eqmark[color]{name}{term}`
#'
#' The term is drawn (in `color`, if given) in the math style where it
#' stands (with `\mathchoice`), or as text outside math. Its box, with the
#' position saved inside it at its left edge and baseline (after TeX's math
#' spacing), and its width, height, and depth, is written to the `.aux` file
#' as the zref label `ggd:name`.
#' @keywords internal
#' @noRd
latex_mark_preamble <- r"(\usepackage{zref-savepos}
\makeatletter
\zref@newprop{ggdwd}{0pt}
\zref@newprop{ggdht}{0pt}
\zref@newprop{ggddp}{0pt}
\zref@addprops{savepos}{ggdwd,ggdht,ggddp}
\newcommand{\ggd@color}[1]{\ifx\relax#1\relax\else\color{#1}\fi}
\newcommand{\ggd@save}[1]{%
  \zref@setcurrent{ggdwd}{\the\wd0}%
  \zref@setcurrent{ggdht}{\the\ht0}%
  \zref@setcurrent{ggddp}{\the\dp0}%
  \hbox{\zsavepos{ggd:#1}\copy0}}
\newcommand{\ggd@mathmark}[4]{%
  \setbox0=\hbox{$\m@th#1\ggd@color{#2}#4$}\ggd@save{#3}}
\newcommand{\eqmark}[3][]{%
  \ifmmode
    \mathchoice{\ggd@mathmark{\displaystyle}{#1}{#2}{#3}}%
      {\ggd@mathmark{\textstyle}{#1}{#2}{#3}}%
      {\ggd@mathmark{\scriptstyle}{#1}{#2}{#3}}%
      {\ggd@mathmark{\scriptscriptstyle}{#1}{#2}{#3}}%
  \else
    \setbox0=\hbox{\ggd@color{#1}#3}\ggd@save{#2}%
  \fi}
\makeatother)"

#' Colors of `\eqmark[color]` given as R colors (e.g., `"red"` or
#' `"#A41E35"`), defined for xcolor; others are left as xcolor names
#' @returns a list: `tex`, with each R color replaced by its LaTeX name, and
#'   `colors`, the `\definecolor` lines each element of `tex` needs
#' @keywords internal
#' @noRd
latex_mark_colors <- function(tex) {
  pattern <- "\\\\eqmark\\[([^]]*)\\]"
  found <- unique(unlist(lapply(
    regmatches(tex, gregexpr(pattern, tex)),
    \(m) sub(pattern, "\\1", m)
  )))
  is_r_color <- vapply(
    found,
    \(col) !inherits(try(grDevices::col2rgb(col), silent = TRUE), "try-error"),
    logical(1)
  )
  r_colors <- found[is_r_color]
  if (length(r_colors) == 0) {
    return(list(tex = tex, colors = rep("", length(tex))))
  }
  names_tex <- paste0("ggdmark", seq_along(r_colors))
  hex <- toupper(substr(c(class_color(r_colors)), 2, 7))
  definitions <- paste0(
    "\\definecolor{", names_tex, "}{HTML}{", hex, "}",
    collapse = "\n"
  )
  for (k in seq_along(r_colors)) {
    tex <- gsub(
      paste0("\\eqmark[", r_colors[k], "]"),
      paste0("\\eqmark[", names_tex[k], "]"),
      tex,
      fixed = TRUE
    )
  }
  list(tex = tex, colors = rep(definitions, length(tex)))
}

#' An empty table of marked terms
#' @keywords internal
#' @noRd
latex_no_marks <- function() {
  data.frame(
    equation = integer(0),
    id = character(0),
    x = numeric(0),
    y = numeric(0),
    width = numeric(0),
    height = numeric(0)
  )
}

#' The boxes of the marked terms of one equation, as fractions of its page
#' (from its lower-left corner), read from the `.aux` file
#' @param ps the page size, from `pdftools::pdf_pagesize()` (in big points)
#' @keywords internal
#' @noRd
latex_read_marks <- function(f_aux, ps) {
  if (!file.exists(f_aux)) {
    return(latex_no_marks())
  }
  l <- grep("^\\\\zref@newlabel\\{ggd:", readLines(f_aux, warn = FALSE), value = TRUE)
  if (length(l) == 0) {
    return(latex_no_marks())
  }
  get <- function(prop) {
    sub(paste0(".*\\\\", prop, "\\{([^}]*)\\}.*"), "\\1", l)
  }
  # positions are in scaled points, sizes in TeX points; both to big points
  sp <- function(s) as.numeric(s) / 65536 * 72 / 72.27
  pt <- function(s) as.numeric(sub("pt$", "", s)) * 72 / 72.27
  x <- sp(get("posx"))
  baseline <- sp(get("posy"))
  depth <- pt(get("ggddp"))
  data.frame(
    equation = 1L,
    id = sub("^\\\\zref@newlabel\\{ggd:([^}]*)\\}.*", "\\1", l),
    x = x / ps$width,
    y = (baseline - depth) / ps$height,
    width = pt(get("ggdwd")) / ps$width,
    height = (pt(get("ggdht")) + depth) / ps$height
  )
}

#' The marked terms of every equation in one table
#' @keywords internal
#' @noRd
latex_bind_marks <- function(marks) {
  marks <- lapply(seq_along(marks), \(k) {
    m <- marks[[k]]
    m$equation <- rep(k, nrow(m))
    m
  })
  out <- do.call(rbind, c(list(latex_no_marks()), marks))
  rownames(out) <- NULL
  out
}

#' The marked terms of an `ob_latex` as rectangles in the diagram, turned
#' and moved with their equation
#' @keywords internal
#' @noRd
latex_marks <- function(x) {
  m <- x@mark_boxes
  # ob_rectangle() cannot hold zero rectangles
  if (nrow(m) == 0) {
    return(NULL)
  }
  k <- m$equation
  n <- length(x@width)
  pick <- \(v) rep_len(v, n)[k]
  width <- pick(x@width)
  height <- pick(x@height)
  hjust <- pick(x@hjust)
  vjust <- pick(x@vjust)
  theta <- pick(x@angle@degree) * pi / 180
  center <- x@center
  cx <- pick(center@x)
  cy <- pick(center@y)
  # each term's center from its image's center, before the image turns
  dx <- (m$x + m$width / 2 - hjust) * width
  dy <- (m$y + m$height / 2 - vjust) * height
  ob_rectangle(
    fill = NA,
    center = ob_point(
      cx + dx * cos(theta) - dy * sin(theta),
      cy + dx * sin(theta) + dy * cos(theta)
    ),
    width = m$width * width,
    height = m$height * height,
    angle = degree(theta * 180 / pi),
    id = m$id
  )
}
