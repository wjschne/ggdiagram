# Wavy lines ----

#' Wavy, zigzag, and coiled lines
#'
#' Lines that wave along their course, as in TikZ's
#' `decorations.pathmorphing` library. Give one to the `distort` property of
#' segments, arcs, paths, Bézier curves, and functions, to [connect()], or to
#' [ob_style()].
#'
#' * `wave_snake()` makes a smooth wave.
#' * `wave_zigzag()` makes a zigzag.
#' * `wave_coil()` makes a coil (e.g., a spring).
#'
#' The name of a wave is the same as the wave with its defaults:
#' `distort = "coil"` is `distort = wave_coil()`.
#'
#' Sizes are in mm, so waves look the same however the plot is scaled. The
#' waves are stretched or squeezed a little, so that a whole number of them
#' fits on the line. A line too short for one wave is drawn straight.
#'
#' A sloped label above or below a wavy segment is moved clear of the waves.
#'
#' The names of ggarrow's distortions, `"sinewave"`, `"sawtooth"`, and
#' `"squarewave"`, also work. They have one size, and no straight part at
#' an arrowhead.
#' @param length The length of each wave along the line, in mm
#' @param width The height of the waves from side to side, in mm
#' @param lead The length of the straight part at each end of the line, in
#'   mm. At an arrowhead, it is measured from the back of the arrowhead.
#' @returns A character string that describes the wave, to give to the
#'   `distort` property of a line
#' @name wave_snake
#' @examples
#' ggdiagram() +
#'   ob_segment(
#'     ob_point(0, 3:1),
#'     ob_point(4, 3:1),
#'     arrow_head = arrowhead(),
#'     distort = c("snake", "zigzag", wave_coil(width = 4, lead = 5))
#'   )
NULL

#' @rdname wave_snake
#' @export
wave_snake <- function(length = 4, width = 1.5, lead = 1) {
  new_wave("snake", length, width, lead)
}

#' @rdname wave_snake
#' @export
wave_zigzag <- function(length = 3, width = 2, lead = 1) {
  new_wave("zigzag", length, width, lead)
}

#' @rdname wave_snake
#' @export
wave_coil <- function(length = 1.5, width = 3, lead = 1) {
  new_wave("coil", length, width, lead)
}

wave_types <- c("snake", "zigzag", "coil")

#' Describe a wave in one string
#'
#' A string, because `distort` holds names, and so that waves are kept, bound,
#' and grouped as the names are.
#' @keywords internal
#' @noRd
new_wave <- function(type, length, width, lead, call = rlang::caller_env()) {
  sizes <- list(length = length, width = width, lead = lead)
  for (nm in names(sizes)) {
    v <- sizes[[nm]]
    least <- if (nm == "length") 0.1 else 0
    if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v < least) {
      cli::cli_abort(
        "{.arg {nm}} must be one number of at least {least}, not {.obj_type_friendly {v}}.",
        call = call
      )
    }
  }
  paste0(
    type,
    "(",
    paste(names(sizes), "=", vapply(sizes, format, "", digits = 6), collapse = ", "),
    ")"
  )
}

#' Read a wave from its string
#' @param x the `distort` of a layer
#' @returns a list with `type`, `length`, `width`, and `lead`, or `NULL` if
#'   `x` is not one of ggdiagram's waves (e.g., one of ggarrow's distortions)
#' @keywords internal
#' @noRd
read_wave <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    return(NULL)
  }
  if (x %in% wave_types) {
    x <- switch(x, snake = wave_snake(), zigzag = wave_zigzag(), coil = wave_coil())
  }
  m <- regmatches(
    x,
    regexec("^(\\w+)\\(length = ([^,]+), width = ([^,]+), lead = ([^)]+)\\)$", x)
  )[[1]]
  if (length(m) == 0 || !(m[2] %in% wave_types)) {
    return(NULL)
  }
  list(
    type = m[2],
    length = as.numeric(m[3]),
    width = as.numeric(m[4]),
    lead = as.numeric(m[5])
  )
}

# Drawing waves ----

#' Have an arrow grob draw its lines as waves
#' @param x the grob ggarrow makes
#' @param wave a list from `read_wave()`, or `NULL`
#' @keywords internal
#' @noRd
wave_lines <- function(x, wave) {
  if (is.null(wave)) {
    return(x)
  }
  if (inherits(x, "arrow_path")) {
    x$ggdiagram_wave <- wave
    class(x) <- unique(c("ggdiagram_wave", class(x)))
  } else if (inherits(x, "gTree")) {
    x$children[] <- lapply(x$children, wave_lines, wave = wave)
  }
  x
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_wave <- function(x) {
  size <- vctrs::field(x$id_rle, "length")
  last <- cumsum(size)
  px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
  py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
  width <- rep_len(grid::convertWidth(x$shaft_width, "mm", valueOnly = TRUE), sum(size))
  lines <- lapply(seq_along(size), \(i) {
    rows <- seq(last[i] - size[i] + 1, last[i])
    # how much of the line its arrowheads (and `resect`) cover
    cover <- shaft_setbacks(x, i, rows[1], last[i])
    wave_path(px[rows], py[rows], width[rows], x$ggdiagram_wave, cover[["start"]], cover[["end"]])
  })
  one <- \(v) unlist(lapply(lines, `[[`, v))
  x$x <- grid::unit(one("x"), "mm")
  x$y <- grid::unit(one("y"), "mm")
  x$shaft_width <- grid::unit(one("width"), "mm")
  x$id_rle <- vctrs::vec_group_rle(
    rep(seq_along(lines), vapply(lines, \(l) length(l$x), integer(1)))
  )
  # the rest of ggdiagram's and ggarrow's steps, with the new lines
  class(x) <- setdiff(class(x), c("ggdiagram_marked", "ggdiagram_wave"))
  grid::makeContent(x)
}

#' The points of a line drawn as a wave
#'
#' @param x,y,width the points of the line and its width at each, in mm
#' @param wave a list from `read_wave()`
#' @param start,end how much of the line its arrowheads cover, in mm. It is
#'   left as it is, with `lead` more.
#' @returns a list with the `x`, `y`, and `width` of the new points
#' @keywords internal
#' @noRd
wave_path <- function(x, y, width, wave, start = 0, end = 0) {
  line <- list(x = x, y = y, width = width)
  if (anyNA(x) || anyNA(y)) {
    return(line)
  }
  d <- c(0, cumsum(sqrt(diff(x)^2 + diff(y)^2)))
  keep <- !duplicated(d)
  if (sum(keep) < 2) {
    return(line)
  }
  d <- d[keep]
  x <- x[keep]
  y <- y[keep]
  width <- width[keep]
  low <- start + wave$lead
  high <- d[length(d)] - end - wave$lead
  if (high - low < wave$length / 2) {
    return(line)
  }
  room <- high - low
  r <- wave$width / 2
  # how far along and to the side of the line, in one wave after another
  if (wave$type == "coil") {
    # From the line down to the bottom of the first loop, then a loop for
    # each wave, and from the bottom of the last back up to the line, so that
    # both ends look the same. The loops lean by `lean`, seen from the side.
    lean <- min(0.7 * r, room / 4)
    k <- max(1, round((room - 2 * lean) / wave$length - 0.5))
    len <- (room - 2 * lean) / (k + 0.5)
    u <- seq(-0.25, k + 0.25, length.out = k * 36 + 19)
    along <- (u + 0.25) * len + lean * (sinpi(2 * u) + 1)
    side <- -r * cospi(2 * u)
  } else {
    k <- max(1, round(room / wave$length))
    if (wave$type == "zigzag") {
      u <- c(0, rep(seq_len(k) - 1, each = 2) + c(0.25, 0.75), k)
      side <- c(0, rep(c(r, -r), k), 0)
    } else {
      u <- seq(0, k, length.out = k * 36 + 1)
      side <- r * sinpi(2 * u)
    }
    along <- u * room / k
  }
  s <- low + along
  at <- \(v, s) stats::approx(d, v, s, rule = 2)$y
  # the direction of the line over about the width of the wave, so that it
  # turns gradually at a corner
  e <- max(r, 0.01)
  theta <- atan2(at(y, s + e) - at(y, s - e), at(x, s + e) - at(x, s - e))
  before <- d < low
  after <- d > high
  list(
    x = c(x[before], at(x, s) - side * sin(theta), x[after]),
    y = c(y[before], at(y, s) + side * cos(theta), y[after]),
    width = c(width[before], at(width, s), width[after])
  )
}
