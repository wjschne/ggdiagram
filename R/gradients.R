# Arrow gradients ----

#' Arrow segments with a color gradient
#'
#' ggarrow does not accept [grid::linearGradient] patterns as colors. This geom lets ggarrow draw each arrow and then replaces the arrow's fill with a gradient running from its first point (fin) to its last point (head). The colors change along the shaft only, so arrowheads and fins stay solid.
#'
#' Gradients require a graphics device that supports them (e.g., ragg, svg, pdf, or cairo png). The `gradient` colors apply to all arrows in the layer. The gradient replaces the `colour` of the arrow body; the stroke is unchanged (set `stroke_colour = NA` to hide it).
#'
#' @section Acknowledgments:
#' The idea of drawing color gradients along arrows was inspired by [ggforce::geom_link()] by Thomas Lin Pedersen. Sampling gradients in a perceptual color space was inspired by Matt DesLauriers' post [Perceptually Smooth Multi-Color Linear Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients).
#'
#' @inheritParams ggarrow::geom_arrow_segment
#' @param gradient Character vector of 2 or more colors, from fin to head. If `NULL`, the arrow is drawn as usual.
#' @param stops Numeric vector of gradient stops, the same length as `gradient`. Defaults to equal spacing.
#' @param space Color space in which the gradient is interpolated: `"oklab"` (the default), `"oklch"`, `"lab"`, `"lch"`, or `"rgb"`. In the perceptual spaces, the gradient is sampled at many closely spaced stops so that the colors blend smoothly and avoid the muddy midpoints of simple RGB interpolation. If `NULL`, the `ggdiagram.gradient_space` option is used (default `"oklab"`).
#' @return A ggplot2 layer
#' @export
#' @examples
#' d <- data.frame(x = c(0, 0), y = c(0, 1), xend = c(1, 1), yend = c(0.3, 0.9))
#' ggplot2::ggplot(d) +
#'   geom_arrow_segment_gradient(
#'     ggplot2::aes(x, y, xend = xend, yend = yend),
#'     gradient = c("#DEEFEC", "#AD7422", "#a41e35"),
#'     linewidth = 6,
#'     stroke_colour = NA
#'   )
geom_arrow_segment_gradient <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  gradient = c("white", "black"),
  stops = NULL,
  space = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  l <- ggarrow::geom_arrow_segment(
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    ...,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes
  )
  l$geom <- GeomArrowSegmentGradient
  l$geom_params$gradient <- gradient
  l$geom_params$stops <- stops
  l$geom_params$space <- space
  l
}

#' @keywords internal
#' @noRd
GeomArrowSegmentGradient <- ggplot2::ggproto(
  "GeomArrowSegmentGradient",
  ggarrow::GeomArrowSegment,
  # ggplot2 only passes parameters named in draw_panel's formals, so they are
  # spelled out here (same as ggarrow::GeomArrowSegment) rather than using `...`
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    linejoin = "round",
    linemitre = 10,
    lineend = "butt",
    na.rm = FALSE,
    arrow = list(head = ggarrow::arrow_head_wings(), fins = NULL, mid = NULL),
    length = list(head = 4, fins = 4, mid = 4),
    justify = 0,
    force_arrow = FALSE,
    mid_place = 0.5,
    resect = list(head = 0, fins = 0),
    sep = 0,
    distort = NULL,
    gradient = NULL,
    stops = NULL,
    space = NULL,
    label_ends = NULL,
    mark = NULL
  ) {
    # ggdiagram's own waves; ggarrow draws the others
    wave <- read_wave(distort)
    grob <- ggplot2::ggproto_parent(ggarrow::GeomArrowSegment, self)$draw_panel(
      data,
      panel_params,
      coord,
      linejoin = linejoin,
      linemitre = linemitre,
      lineend = lineend,
      na.rm = na.rm,
      arrow = arrow,
      length = length,
      justify = justify,
      force_arrow = force_arrow,
      mid_place = mid_place,
      resect = resect,
      sep = sep,
      distort = if (is.null(wave) && !identical(is.na(distort), TRUE)) distort
    )
    grob <- label_end_resect(grob, label_ends, panel_params, coord)
    if (length(gradient) > 1L) {
      grob <- gradient_arrows(
        grob,
        gradient,
        stops %||% seq(0, 1, length.out = length(gradient)),
        space
      )
    }
    # outermost, so arrowheads are fitted before the gradient is placed
    mark_lines(wave_lines(check_short_arrows(grob), wave), mark)
  }
)

#' The geom ggdiagram draws straight arrows with: ggarrow's, with a gradient
#' when one is specified, and a warning when arrows are too short for their
#' arrowheads (check_short_arrows())
#' @keywords internal
#' @noRd
geom_arrow_segment_maybe_gradient <- function(..., gradient = NULL, mark = NULL) {
  l <- geom_arrow_segment_gradient(
    ...,
    gradient = if (length(gradient) > 1L) gradient
  )
  l$geom_params$mark <- mark
  l
}

#' Expand a gradient into many stops interpolated in a perceptual color space
#'
#' Gradients drawn by graphics devices interpolate linearly in sRGB between stops, which makes dull midpoints. Sampling the gradient densely in a perceptual space (e.g., OKLab) and passing all the samples as stops gives smoother, more even gradients.
#' @param colors character vector of colors
#' @param stops numeric vector of stop positions, same length as `colors`
#' @param space one of "oklab", "oklch", "lab", "lch", "rgb"
#' @param n approximate number of sampled stops
#' @return list with `colours` and `stops`
#' @keywords internal
#' @noRd
expand_gradient <- function(colors, stops, space = NULL, n = 32L) {
  space <- space %||% diagram_option("gradient_space")
  space <- rlang::arg_match(space, c("oklab", "oklch", "lab", "lch", "rgb"))
  if (space == "rgb" || length(colors) < 2L) {
    return(list(colours = colors, stops = stops))
  }
  pos <- sort(unique(c(stops, seq(min(stops), max(stops), length.out = n))))
  list(
    colours = gradient_colours_at(colors, stops, pos, space),
    stops = pos
  )
}

#' Colors of a gradient at given positions
#'
#' Interpolates the gradient defined by `colors` and `stops` at `pos`, in the given color space.
#' @param colors character vector of colors
#' @param stops numeric vector of stop positions, same length as `colors`
#' @param pos numeric vector of positions at which to evaluate the gradient
#' @param space one of "oklab", "oklch", "lab", "lch", "rgb"
#' @return character vector of colors, same length as `pos`
#' @keywords internal
#' @noRd
gradient_colours_at <- function(colors, stops, pos, space = "oklab") {
  o <- order(stops)
  colors <- colors[o]
  stops <- stops[o]
  pos <- pmin(pmax(pos, min(stops)), max(stops))
  m <- farver::decode_colour(
    colors,
    alpha = TRUE,
    to = space,
    na_value = "transparent"
  )
  alpha <- m[, "alpha"]
  m <- m[, setdiff(colnames(m), "alpha"), drop = FALSE]
  # interval of the user's stops containing each position
  k <- pmin(
    findInterval(pos, stops, rightmost.closed = TRUE),
    length(stops) - 1L
  )
  k <- pmax(k, 1L)
  width <- stops[k + 1L] - stops[k]
  t <- ifelse(width > 0, (pos - stops[k]) / width, 0)
  out <- m[k, , drop = FALSE] +
    t * (m[k + 1L, , drop = FALSE] - m[k, , drop = FALSE])
  if (space %in% c("oklch", "lch")) {
    # hue is the 3rd channel, in degrees; take the shorter arc
    h1 <- m[k, 3]
    dh <- ((m[k + 1L, 3] - h1 + 180) %% 360) - 180
    out[, 3] <- (h1 + t * dh) %% 360
  }
  farver::encode_colour(
    out,
    alpha = alpha[k] + t * (alpha[k + 1L] - alpha[k]),
    from = space
  )
}

#' Gradient stops that follow a path's length rather than its chord
#'
#' A linear gradient colors each point by its projection onto the line from the path's first point to its last point. On a curved path, the ends run nearly perpendicular to that line, so the color barely changes there and changes abruptly in the middle. This function places the gradient's stops along the chord so that, along the path itself, the color changes in proportion to the distance traveled.
#'
#' If `start` or `end` are positive, the gradient runs only over the part of the path between them, and the ends of the path keep the first and last colors. This keeps arrowheads (and fins) solid.
#' @param x,y numeric vectors of path coordinates
#' @param colors,stops,space gradient specification (see `expand_gradient()`)
#' @param n number of sampled stops
#' @param start,end distances along the path (in the units of `x` and `y`) from the first and last points to where the gradient starts and ends
#' @return list with `colours` and `stops`, or `NULL` if no remapping is needed or possible
#' @keywords internal
#' @noRd
path_gradient_stops <- function(
  x,
  y,
  colors,
  stops,
  space = NULL,
  n = 64L,
  start = 0,
  end = 0
) {
  space <- space %||% diagram_option("gradient_space")
  space <- rlang::arg_match(space, c("oklab", "oklch", "lab", "lch", "rgb"))
  np <- length(x)
  if (np < 2L || length(colors) < 2L) {
    return(NULL)
  }
  dx <- x[np] - x[1]
  dy <- y[np] - y[1]
  chord2 <- dx^2 + dy^2
  seg <- sqrt(diff(x)^2 + diff(y)^2)
  total <- sum(seg)
  if (!is.finite(chord2) || chord2 <= 0 || !is.finite(total) || total <= 0) {
    return(NULL)
  }
  # part of the path (as fractions of its length) over which colors change
  a <- max(start, 0, na.rm = TRUE) / total
  b <- 1 - max(end, 0, na.rm = TRUE) / total
  if (b - a < 0.1) {
    # too little shaft left: spread the gradient over the whole path
    a <- 0
    b <- 1
  }
  # fraction of path length traveled at each point
  s <- c(0, cumsum(seg)) / total
  # position of each point along the chord (the gradient's axis)
  t <- ((x - x[1]) * dx + (y - y[1]) * dy) / chord2
  straight <- max(abs(t - s)) < 1e-3
  if (straight && a == 0 && b == 1) {
    # the linear gradient already follows the path
    return(NULL)
  }
  pos <- seq(0, 1, length.out = n)
  if (straight) {
    s_at <- pos
  } else {
    t <- pmin(pmax(cummax(t), 0), 1)
    keep <- !duplicated(t)
    if (sum(keep) < 2L) {
      return(NULL)
    }
    s_at <- stats::approx(t[keep], s[keep], xout = pos, rule = 2)$y
  }
  u <- pmin(pmax((s_at - a) / (b - a), 0), 1)
  list(
    colours = gradient_colours_at(colors, stops, u, space),
    stops = pos
  )
}

#' How far an arrow ornament sets back the arrow's shaft
#'
#' Mirrors how ggarrow sizes arrowheads and fins: the shaft ends where the ornament begins. Returns 0 if the ornament is absent or cannot be measured.
#' @param ornament an ornament matrix, function, or list of them (one per arrow), or `NULL`
#' @param length ornament length (unit or mm)
#' @param width shaft width at that end, in mm
#' @param resect resection at that end, in mm
#' @param i which arrow
#' @return setback in mm
#' @keywords internal
#' @noRd
ornament_setback <- function(ornament, length, width, resect, i = 1L) {
  tryCatch(
    {
      if (is.list(ornament) && !is.matrix(ornament)) {
        ornament <- ornament[[min(i, length(ornament))]]
      }
      if (is.null(ornament)) {
        return(0)
      }
      len <- if (grid::is.unit(length)) {
        grid::convertWidth(length, "mm", valueOnly = TRUE)
      } else {
        as.numeric(length)
      }
      len <- len[min(i, length(len))]
      if (is.function(ornament)) {
        o <- ornament(length = len, width = width, resect = resect)
        return(attr(o, "resect") %||% 0)
      }
      if (is.matrix(ornament)) {
        y_range <- diff(range(ornament[, "y"]))
        len <- max(len, if (y_range > 0) width / y_range else 0)
        len <- len * (attr(ornament, "length") %||% max(ornament[, "x"]))
        return((attr(ornament, "resect") %||% 1) * len)
      }
      0
    },
    error = function(e) 0
  )
}

#' Distance from each end of an arrow's path to where its shaft is drawn
#'
#' @param x an `arrow_path` grob
#' @param i which arrow
#' @param first,last indices of the arrow's first and last points
#' @return numeric vector with `start` and `end`, in mm
#' @keywords internal
#' @noRd
shaft_setbacks <- function(x, i, first, last) {
  tryCatch(
    {
      mm <- function(u, k = i) {
        if (is.null(u)) {
          return(0)
        }
        v <- if (grid::is.unit(u)) {
          grid::convertWidth(u, "mm", valueOnly = TRUE)
        } else {
          as.numeric(u)
        }
        if (length(v) == 0L) 0 else v[min(k, length(v))]
      }
      width <- grid::convertWidth(x$shaft_width, "mm", valueOnly = TRUE)
      justify <- x$justify %||% 0
      justify <- justify[min(i, length(justify))]
      r_head <- mm(x$resect$head)
      r_fins <- mm(x$resect$fins)
      head <- ornament_setback(
        x$arrow_head,
        x$length_head,
        width[min(last, length(width))],
        r_head,
        i
      )
      fins <- ornament_setback(
        x$arrow_fins,
        x$length_fins,
        width[min(first, length(width))],
        r_fins,
        i
      )
      c(
        start = r_fins + fins * (1 - justify),
        end = r_head + head * (1 - justify)
      )
    },
    error = function(e) c(start = 0, end = 0)
  )
}

#' Mark arrow grobs so that drawing them checks for arrows too short for
#' their arrowheads (makeContent.ggdiagram_arrow_check())
#' @keywords internal
#' @noRd
check_short_arrows <- function(x) {
  if (inherits(x, "arrow_path")) {
    class(x) <- unique(c("ggdiagram_arrow_check", class(x)))
    return(x)
  }
  if (inherits(x, "gTree")) {
    x$children[] <- lapply(x$children, check_short_arrows)
  }
  x
}

#' Whether ggarrow leaves out a line cut back from both ends
#'
#' Follows ggarrow's resection: from the end, the points closer to the end
#' than the cut (in a straight line, not along the line) are removed, and the
#' line ends where it crosses that distance; then the same from the start.
#' The arrow is left out when every point is removed at either end.
#' @param x,y the points of one line, in mm
#' @param start,end the cuts at the start (fins) and end (head), in mm
#' @returns `TRUE` if the line is used up
#' @keywords internal
#' @noRd
line_used_up <- function(x, y, start, end) {
  n <- length(x)
  if (n < 2L) {
    return(TRUE)
  }
  if (end > 0) {
    d <- sqrt((x - x[n])^2 + (y - y[n])^2)
    far <- which(d >= end)
    if (length(far) == 0L) {
      return(TRUE)
    }
    k <- max(far)
    if (k < n) {
      t <- (d[k] - end) / (d[k] - d[k + 1L])
      nx <- x[k] + t * (x[k + 1L] - x[k])
      ny <- y[k] + t * (y[k + 1L] - y[k])
      x <- c(x[seq_len(k)], nx)
      y <- c(y[seq_len(k)], ny)
    }
  }
  if (start > 0) {
    d <- sqrt((x - x[1L])^2 + (y - y[1L])^2)
    if (!any(d >= start)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Find the arrows of an arrow grob that ggarrow will leave out
#'
#' ggarrow cuts each arrow's line back from the head and from the fins by
#' the length of each (and by `resect`), and leaves out an arrow whose line
#' is used up, unless `force_arrow` is set (line_used_up()). Whether that
#' happens depends on the size of the figure, because arrowheads are sized
#' in mm, so it is checked when the arrow is drawn.
#' @param x an `arrow_path` grob, drawn in its viewport
#' @returns `NULL` if no arrow is left out, else a list with `which` (the
#'   arrows left out), the points `px` and `py` in mm, and each arrow's
#'   `first` and `last` point
#' @keywords internal
#' @noRd
find_short_arrows <- function(x) {
  if (
    isTRUE(any(x$force_arrow)) ||
      (is.null(x$arrow_head) && is.null(x$arrow_fins))
  ) {
    return(NULL)
  }
  tryCatch(
    {
      len <- vctrs::field(x$id_rle, "length")
      n <- length(len)
      px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
      py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
      last <- cumsum(len)
      first <- last - len + 1L
      # The cuts depend only on which head, fins, lengths, resections, and
      # justification an arrow takes (each recycled by arrow) and on the
      # width of its line at its ends, so they are worked out once for each
      # combination.
      width <- grid::convertWidth(x$shaft_width, "mm", valueOnly = TRUE)
      pick <- \(v, i) if (length(v) == 0L) 0L else min(i, length(v))
      n_orn <- \(o) if (is.list(o) && !is.matrix(o)) length(o) else 1L
      key <- vapply(seq_len(n), \(i) {
        paste(
          min(i, n_orn(x$arrow_head)), min(i, n_orn(x$arrow_fins)),
          pick(x$length_head, i), pick(x$length_fins, i),
          pick(x$resect$head, i), pick(x$resect$fins, i),
          pick(x$justify, i),
          width[pick(width, last[i])], width[pick(width, first[i])]
        )
      }, character(1))
      todo <- match(unique(key), key)
      cuts <- lapply(todo, \(i) shaft_setbacks(x, i, first[i], last[i]))
      cuts <- cuts[match(key, key[todo])]
      short <- which(vapply(seq_len(n), \(i) {
        j <- first[i]:last[i]
        line_used_up(px[j], py[j], cuts[[i]][["start"]], cuts[[i]][["end"]])
      }, logical(1)))
      if (length(short) == 0L) {
        return(NULL)
      }
      list(which = short, px = px, py = py, first = first, last = last)
    },
    error = function(e) NULL
  )
}

#' Count the arrows of an arrow grob that ggarrow will leave out
#' @param x an `arrow_path` grob, drawn in its viewport
#' @returns the number of arrows left out
#' @keywords internal
#' @noRd
count_short_arrows <- function(x) {
  length(find_short_arrows(x)$which)
}

#' Make the arrowheads and fins of short arrows smaller so they are drawn
#'
#' For each arrow that ggarrow would leave out, the head and fins are
#' scaled down together, by the largest factor that leaves a shaft at least
#' as long as they cut back (so that the head never takes more than about
#' half of the line). Arrows that do not fit even with tiny heads (e.g.,
#' because of `resect`, or because a head cannot be narrower than its
#' line) are left as they are.
#' @param x an `arrow_path` grob, drawn in its viewport
#' @param short the result of find_short_arrows()
#' @returns a list with the grob `x` and `left`, which arrows are still
#'   left out
#' @keywords internal
#' @noRd
shrink_short_arrows <- function(x, short) {
  n <- length(short$first)
  per_arrow <- function(u) {
    if (is.null(u) || length(u) == 0L) {
      return(NULL)
    }
    v <- if (grid::is.unit(u)) {
      grid::convertWidth(u, "mm", valueOnly = TRUE)
    } else {
      as.numeric(u)
    }
    rep_len(v, n)
  }
  len_head <- per_arrow(x$length_head)
  len_fins <- per_arrow(x$length_fins)
  if (is.null(len_head) && is.null(len_fins)) {
    return(list(x = x, left = short$which))
  }
  left <- integer(0)
  for (i in short$which) {
    j <- short$first[i]:short$last[i]
    # the cuts with heads and fins scaled by f, doubled apart from resect
    fits <- function(f) {
      y <- x
      if (!is.null(len_head)) y$length_head <- grid::unit(len_head * f, "mm")
      if (!is.null(len_fins)) y$length_fins <- grid::unit(len_fins * f, "mm")
      cut <- shaft_setbacks(y, i, short$first[i], short$last[i])
      r_head <- shaft_setbacks(
        utils::modifyList(y, list(arrow_head = NULL, arrow_fins = NULL)),
        i, short$first[i], short$last[i]
      )
      !line_used_up(
        short$px[j], short$py[j],
        2 * cut[["start"]] - r_head[["start"]],
        2 * cut[["end"]] - r_head[["end"]]
      )
    }
    lo <- 0.02
    if (!fits(lo)) {
      left <- c(left, i)
      next
    }
    hi <- 1
    for (k in seq_len(12)) {
      mid <- (lo + hi) / 2
      if (fits(mid)) lo <- mid else hi <- mid
    }
    if (!is.null(len_head)) len_head[i] <- len_head[i] * lo
    if (!is.null(len_fins)) len_fins[i] <- len_fins[i] * lo
  }
  if (!is.null(len_head)) x$length_head <- grid::unit(len_head, "mm")
  if (!is.null(len_fins)) x$length_fins <- grid::unit(len_fins, "mm")
  list(x = x, left = left)
}

#' How long an arrow ornament is, from its tip to the back of its barbs
#'
#' The shaft ends where the ornament is notched (ornament_setback()), and the
#' barbs of a swept-back head reach farther back than that.
#' @inheritParams ornament_setback
#' @returns length in mm
#' @keywords internal
#' @noRd
ornament_extent <- function(ornament, length, width, resect, i = 1L) {
  setback <- ornament_setback(ornament, length, width, resect, i)
  if (is.list(ornament) && !is.matrix(ornament)) {
    ornament <- ornament[[min(i, length(ornament))]]
  }
  if (!is.matrix(ornament)) {
    return(setback)
  }
  scale <- length[min(i, length(length))] * (attr(ornament, "length") %||% 1)
  max(setback, scale * (max(ornament[, 1]) - min(ornament[, 1])))
}

#' How long the last leg of a line is
#'
#' @param x,y the points of one line, in mm
#' @param sharp the least turn (in degrees) that is a corner. The points of a
#'   curve, or of a rounded corner, turn less than this at each point.
#' @returns the distance from the last corner to the end, in mm, or `Inf` if
#'   the line has no corners
#' @keywords internal
#' @noRd
last_leg <- function(x, y, sharp = 30) {
  dx <- diff(x)
  dy <- diff(y)
  keep <- which(sqrt(dx^2 + dy^2) > 1e-8)
  if (length(keep) < 2L) {
    return(Inf)
  }
  dx <- dx[keep]
  dy <- dy[keep]
  n <- length(dx)
  turn <- atan2(
    dx[-n] * dy[-1] - dy[-n] * dx[-1],
    dx[-n] * dx[-1] + dy[-n] * dy[-1]
  )
  corner <- which(abs(turn) * 180 / pi >= sharp)
  if (length(corner) == 0L) {
    return(Inf)
  }
  leg <- seq(max(corner) + 1L, n)
  sum(sqrt(dx[leg]^2 + dy[leg]^2))
}

#' The rounded corner nearest the end of a line
#'
#' `round_route_corners()` draws a corner as a quarter circle: steps of one
#' length that turn by one angle. A line that is all one arc, or a curve whose
#' steps differ, has no corner.
#' @param x,y the points of one line, in mm
#' @returns `NULL` if there is none, or a list: `i`, the points of the corner;
#'   `at`, where it would be if it were square; `into` and `out`, the
#'   directions of the legs before and after it; its `radius`; and `leg`, how
#'   far it is from `at` to the end of the line
#' @keywords internal
#' @noRd
last_round_corner <- function(x, y) {
  xy <- cbind(x, y)
  step <- diff(xy)
  size <- sqrt(rowSums(step^2))
  n <- length(size)
  if (n < 6L || any(size < 1e-8)) {
    return(NULL)
  }
  k <- seq_len(n - 1L)
  turn <- atan2(
    step[k, 1] * step[k + 1L, 2] - step[k, 2] * step[k + 1L, 1],
    step[k, 1] * step[k + 1L, 1] + step[k, 2] * step[k + 1L, 2]
  )
  alike <- \(a, b) abs(a - b) <= 1e-3 * abs(b)
  # the last step of the corner: that of the line, if there is no leg after it
  e <- if (alike(size[n], size[n - 1L])) n else n - 1L
  angle <- turn[e - 1L]
  steps <- round(pi / 2 / abs(angle))
  if (!is.finite(steps) || steps < 4 || steps > e || abs(steps * abs(angle) - pi / 2) > 0.02) {
    return(NULL)
  }
  same <- \(from) {
    all(alike(size[from:e], size[e])) && all(alike(turn[from:(e - 1L)], angle))
  }
  s <- e - steps + 1L
  if (!same(s) || same(1L)) {
    return(NULL)
  }
  rotate_by <- \(v, a) c(v[1] * cos(a) - v[2] * sin(a), v[1] * sin(a) + v[2] * cos(a))
  into <- rotate_by(step[s, ] / size[s], -angle / 2)
  out <- rotate_by(step[e, ] / size[e], angle / 2)
  radius <- size[e] / 2 / sin(abs(angle) / 2)
  end <- xy[e + 1L, ]
  list(
    # the line still ends where it did if the corner has the whole leg
    i = s:min(e + 1L, n),
    at = end - radius * out,
    into = into,
    out = out,
    radius = radius,
    leg = radius + sqrt(sum((xy[n + 1L, ] - end)^2))
  )
}

#' The points of a rounded corner drawn with another radius
#' @param corner from last_round_corner()
#' @returns a matrix with as many points
#' @keywords internal
#' @noRd
redraw_corner <- function(corner, radius) {
  a <- seq(0, pi / 2, length.out = length(corner$i))
  center <- corner$at - radius * corner$into + radius * corner$out
  cbind(
    center[1] - radius * cos(a) * corner$out[1] + radius * sin(a) * corner$into[1],
    center[2] - radius * cos(a) * corner$out[2] + radius * sin(a) * corner$into[2]
  )
}

#' Make arrowheads and fins smaller to fit the legs they are on
#'
#' ggarrow cuts a line back from its end in a straight line, and turns the
#' head toward the cut. A head longer than the last leg of an elbow connector
#' is then turned toward the leg before, which is drawn thinner and thinner up
#' to it. So that the head stays on its own leg, it is made just small enough
#' that its barbs clear the corner by the width of the line. Fins are fitted
#' to the first leg in the same way. Curves have no legs, and are left alone,
#' as are heads for which `resect` leaves no room.
#'
#' A rounded corner takes part of the leg. It is drawn tighter first, and the
#' head is made smaller only if a square corner would not leave it enough room.
#' @param x an `arrow_path` grob, in the viewport it is drawn in
#' @returns `x`, with other `length_head`, `length_fins`, and corners if needed
#' @keywords internal
#' @noRd
fit_heads_to_legs <- function(x) {
  if (
    !diagram_option("shrink_arrowheads") ||
      isTRUE(any(x$force_arrow)) ||
      (is.null(x$arrow_head) && is.null(x$arrow_fins)) ||
      # a wave leaves room for its heads
      !is.null(x$ggdiagram_wave)
  ) {
    return(x)
  }
  tryCatch(
    {
      len <- vctrs::field(x$id_rle, "length")
      if (all(len < 3L)) {
        return(x)
      }
      n <- length(len)
      last <- cumsum(len)
      first <- last - len + 1L
      px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
      py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
      mm <- \(u) if (grid::is.unit(u)) grid::convertWidth(u, "mm", valueOnly = TRUE) else as.numeric(u)
      pick <- \(v, i) if (length(v) == 0L) 0 else v[min(i, length(v))]
      width <- mm(x$shaft_width)
      justify <- x$justify %||% 0
      tightened <- FALSE
      for (end in c("head", "fins")) {
        ornament <- x[[paste0("arrow_", end)]]
        size <- mm(x[[paste0("length_", end)]])
        if (is.null(ornament) || length(size) == 0L) {
          next
        }
        size <- rep_len(size, n)
        resect <- mm(x$resect[[end]])
        fitted <- size
        for (i in which(len >= 3L)) {
          j <- first[i]:last[i]
          if (end == "fins") {
            j <- rev(j)
          }
          corner <- last_round_corner(px[j], py[j])
          leg <- if (is.null(corner)) last_leg(px[j], py[j]) else corner$leg
          if (!is.finite(leg)) {
            next
          }
          w <- pick(width, j[length(j)])
          needs <- ornament_extent(ornament, size, w, pick(resect, i), i) *
            (1 - pick(justify, i))
          # half the width of the leg before, and a line's width to spare
          room <- leg - pick(resect, i) - 1.5 * w
          if (room > 0 && needs > room) {
            fitted[i] <- size[i] * room / needs
          }
          if (!is.null(corner) && room > 0) {
            # (not 0, which would put all of its points in one place)
            radius <- max(0.01, leg - pick(resect, i) - min(needs, room) - 0.5 * w)
            if (radius < corner$radius) {
              xy <- redraw_corner(corner, radius)
              px[j[corner$i]] <- xy[, 1]
              py[j[corner$i]] <- xy[, 2]
              tightened <- TRUE
            }
          }
        }
        if (any(fitted != size)) {
          x[[paste0("length_", end)]] <- grid::unit(fitted, "mm")
        }
      }
      if (tightened) {
        x$x <- grid::unit(px, "mm")
        x$y <- grid::unit(py, "mm")
      }
      x
    },
    error = function(e) x
  )
}

#' Fit arrowheads to short arrows, and warn about arrows that still cannot
#' be drawn, then let ggarrow draw them
#'
#' Arrowheads are made smaller to fit short arrows, and the last legs of elbow
#' connectors (fit_heads_to_legs()), unless
#' `options(ggdiagram.shrink_arrowheads = FALSE)`.
#' @param x an `arrow_path` grob marked by check_short_arrows()
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_arrow_check <- function(x) {
  x <- fit_heads_to_legs(x)
  short <- find_short_arrows(x)
  left <- short$which
  if (length(left) > 0 && diagram_option("shrink_arrowheads")) {
    fitted <- tryCatch(
      shrink_short_arrows(x, short),
      error = function(e) list(x = x, left = left)
    )
    x <- fitted$x
    left <- fitted$left
  }
  n <- length(left)
  if (is.list(the$short_arrows)) {
    # check_diagram() lists them instead
    the$short_arrows <- c(the$short_arrows, purrr::map(left, \(i) {
      j <- short$first[i]:short$last[i]
      c(mean(short$px[j]), mean(short$py[j]))
    }))
  } else if (n > 0) {
    cli::cli_warn(
      c(
        "{n} arrow{?s} {?is/are} too short for {?its/their} arrowheads and {?is/are} not drawn.",
        i = "Use a smaller {.arg arrowhead_length} (or {.fn set_default_arrowhead_length}), less {.arg resect}, or a larger figure."
      ),
      call = NULL,
      .frequency = "regularly",
      .frequency_id = "ggdiagram_short_arrows"
    )
  }
  NextMethod()
}

#' Replace the fill of each arrow grob with a fin-to-head gradient
#' @keywords internal
#' @noRd
gradient_arrows <- function(x, colors, stops, space = NULL) {
  if (inherits(x, "arrow_path")) {
    # The gradient is built at draw time (see makeContent method below),
    # because grid resolves a pattern's coordinates relative to the bounding
    # box of the shape it fills, which is known only after ggarrow has
    # turned the path into polygons.
    x$ggdiagram_gradient <- list(colors = colors, stops = stops, space = space)
    class(x) <- unique(c("ggdiagram_gradient_arrow", class(x)))
    return(x)
  }
  if (inherits(x, "gTree")) {
    x$children[] <- lapply(
      x$children,
      gradient_arrows,
      colors = colors,
      stops = stops,
      space = space
    )
  }
  x
}

#' Draw a ggarrow path with a fin-to-head gradient fill
#'
#' Lets ggarrow build the arrow polygons, then fills each arrow with a linear gradient from its first point to its last point. Grid places a pattern relative to the bounding box of the shape it fills, so the gradient's end points are given in npc of each arrow's bounding box. Stops are placed so that the color changes evenly along the visible shaft, from where the fins (or resection) end to where the arrowhead begins, leaving arrowheads and fins solid (see `path_gradient_stops()`).
#' @param x an `arrow_path` grob with a `ggdiagram_gradient` element
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_gradient_arrow <- function(x) {
  spec <- x$ggdiagram_gradient
  x <- NextMethod()
  if (length(x$children) != 1L || !inherits(x$children[[1]], "pathgrob")) {
    return(x)
  }
  poly <- x$children[[1]]
  len <- vctrs::field(x$id_rle, "length")
  id <- rep(seq_along(len), len)
  px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
  py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
  first <- match(unique(id), id)
  last <- length(id) + 1L - match(unique(id), rev(id))

  # bounding box of each arrow polygon, in mm
  qx <- grid::convertX(poly$x, "mm", valueOnly = TRUE)
  qy <- grid::convertY(poly$y, "mm", valueOnly = TRUE)
  path_len <- poly$pathId.lengths %||% length(qx)
  path_id <- rep(seq_along(path_len), path_len)
  n_path <- length(path_len)
  if (n_path > length(first)) {
    return(x)
  }

  gs <- expand_gradient(spec$colors, spec$stops, spec$space)
  to_npc <- function(v, r) {
    w <- r[2] - r[1]
    if (w > 0) (v - r[1]) / w else 0.5
  }
  poly$gp$fill <- lapply(seq_len(n_path), function(i) {
    rx <- range(qx[path_id == i])
    ry <- range(qy[path_id == i])
    idx <- first[i]:last[i]
    setback <- shaft_setbacks(x, i, first[i], last[i])
    gi <- path_gradient_stops(
      px[idx],
      py[idx],
      spec$colors,
      spec$stops,
      spec$space,
      start = setback[["start"]],
      end = setback[["end"]]
    ) %||%
      gs
    grid::linearGradient(
      colours = gi$colours,
      stops = gi$stops,
      x1 = to_npc(px[first[i]], rx),
      y1 = to_npc(py[first[i]], ry),
      x2 = to_npc(px[last[i]], rx),
      y2 = to_npc(py[last[i]], ry),
      default.units = "npc",
      extend = "pad",
      group = FALSE
    )
  })
  if (n_path == 1L) {
    poly$gp$fill <- poly$gp$fill[[1]]
  }
  grid::setChildren(x, grid::gList(poly))
}

#' Arrows and paths with a color gradient
#'
#' Like [geom_arrow_segment_gradient()], but for [ggarrow::geom_arrow()], which draws paths and curves. The gradient runs in a straight line from each path's first point (fin) to its last point (head), with its stops placed so that the color changes evenly along the length of the shaft, leaving arrowheads and fins solid. Paths that double back on themselves (e.g., arcs of more than 180 degrees) are colored only approximately.
#'
#' @section Acknowledgments:
#' The idea of drawing color gradients along arrows was inspired by [ggforce::geom_link()] by Thomas Lin Pedersen. Sampling gradients in a perceptual color space was inspired by Matt DesLauriers' post [Perceptually Smooth Multi-Color Linear Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients).
#'
#' @inheritParams ggarrow::geom_arrow
#' @inheritParams geom_arrow_segment_gradient
#' @return A ggplot2 layer
#' @export
#' @examples
#' d <- data.frame(x = c(0, 1, 2), y = c(0, 1, 0))
#' ggplot2::ggplot(d) +
#'   geom_arrow_gradient(
#'     ggplot2::aes(x, y),
#'     gradient = c("#DEEFEC", "#a41e35"),
#'     linewidth = 6,
#'     stroke_colour = NA
#'   )
geom_arrow_gradient <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  gradient = c("white", "black"),
  stops = NULL,
  space = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  l <- ggarrow::geom_arrow(
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    ...,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes
  )
  l$geom <- GeomArrowGradient
  l$geom_params$gradient <- gradient
  l$geom_params$stops <- stops
  l$geom_params$space <- space
  l
}

#' @keywords internal
#' @noRd
GeomArrowGradient <- ggplot2::ggproto(
  "GeomArrowGradient",
  ggarrow::GeomArrow,
  # ggplot2 only passes parameters named in draw_panel's formals, so they are
  # spelled out here (same as ggarrow::GeomArrow) rather than using `...`
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    lineend = "butt",
    linejoin = "round",
    linemitre = 10,
    na.rm = FALSE,
    arrow = list(head = ggarrow::arrow_head_wings(), fins = NULL, mid = NULL),
    length = list(head = 4, fins = 4, mid = 4),
    justify = 0,
    force_arrow = FALSE,
    mid_place = 0.5,
    sep = 0,
    resect = list(head = 0, fins = 0),
    distort = NULL,
    gradient = NULL,
    stops = NULL,
    space = NULL,
    label_ends = NULL,
    page_bend = NULL,
    mark = NULL
  ) {
    # ggdiagram's own waves; ggarrow draws the others
    wave <- read_wave(distort)
    grob <- ggplot2::ggproto_parent(ggarrow::GeomArrow, self)$draw_panel(
      data,
      panel_params,
      coord,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      na.rm = na.rm,
      arrow = arrow,
      length = length,
      justify = justify,
      force_arrow = force_arrow,
      mid_place = mid_place,
      sep = sep,
      resect = resect,
      distort = if (is.null(wave) && !identical(is.na(distort), TRUE)) distort
    )
    grob <- label_end_resect(grob, label_ends, panel_params, coord, page_bend)
    if (length(gradient) > 1L) {
      grob <- gradient_arrows(
        grob,
        gradient,
        stops %||% seq(0, 1, length.out = length(gradient)),
        space
      )
    }
    # outermost, so arrowheads are fitted before the gradient is placed
    mark_lines(wave_lines(check_short_arrows(grob), wave), mark) |>
      page_bend_grob(page_bend)
  }
)

#' The geom ggdiagram draws paths and curves with: ggarrow's, with a
#' gradient when one is specified, and a warning when arrows are too short
#' for their arrowheads (check_short_arrows())
#' @keywords internal
#' @noRd
geom_arrow_maybe_gradient <- function(..., gradient = NULL, mark = NULL) {
  l <- geom_arrow_gradient(
    ...,
    gradient = if (length(gradient) > 1L) gradient
  )
  l$geom_params$mark <- mark
  l
}

# Connector colors ----

#' The color a shape gives its connectors and variances
#'
#' That of its outline as it is drawn: its `color`, or black if `color` is
#' not set. A shape with no outline gives its `fill`, or black if it has none
#' either. `NA` in every row, or `"transparent"` in a bound object, is no
#' outline, and `NA` beside colors that are set is not set (ARG-2b). Some
#' shapes have no outline when `color` is not set (ARG-2c).
#'
#' A fill that suits a shape can be too pale for a line, so it is made darker
#' (or lighter, on dark paper) until it can be read as text can
#' (`readable_color()`). An arrow and its label then have the same color. The
#' color of an outline is already that of a line, and is kept.
#' @param x a shape, line, point, or label
#' @param n the number of colors needed
#' @returns a character vector of length `n`
#' @keywords internal
#' @noRd
connect_end_color <- function(x, n) {
  get_chr <- function(prop) {
    v <- if (S7::prop_exists(x, prop)) {
      as.character(S7::prop(x, prop))
    } else {
      character(0)
    }
    if (length(v) == 0L) NA_character_ else v
  }
  # a label's `color` is its text and its `fill` a background (white by
  # default), so a label gives the line around its box (`label.color`), or
  # black
  if (S7::S7_inherits(x, ob_label)) {
    col <- rep_len(get_chr("label.color"), n)
    return(dplyr::if_else(!is.na(col), col, diagram_option("ink")))
  }
  is_none <- \(v) is.na(v) | v == "transparent"
  color <- if (S7::prop_exists(x, "color")) as.character(x@color) else character(0)
  if (length(color) == 0 || (anyNA(color) && !all(is.na(color)))) {
    # not set, in some rows or all of them
    unset <- if (length(color) == 0) TRUE else is.na(color)
    color <- if (length(color) == 0) NA_character_ else color
    bare <- list(ob_polygon, ob_ngon, ob_star, ob_intercept)
    closed_arc <- S7::S7_inherits(x, ob_arc) && all(x@type != "arc")
    if (!closed_arc && !any(vapply(bare, \(cl) S7::S7_inherits(x, cl), logical(1)))) {
      color[unset] <- diagram_option("ink")
    }
  }
  color <- rep_len(color, n)
  fill <- rep_len(get_chr("fill"), n)
  filled <- is_none(color) & !is_none(fill)
  fill[is_none(fill)] <- diagram_option("ink")
  fill[filled] <- readable_color(fill[filled], rep_len(paper_color(), sum(filled)))
  dplyr::if_else(is_none(color), fill, color)
}

#' Default color or gradient for connectors
#'
#' If the `from` and `to` objects have different colors, the connector gets a gradient from the `from` color to the `to` color. Otherwise it gets the common color. The color of each object is given by connect_end_color().
#' Nothing is changed if the user specified `color`, `gradient`, or a style with either.
#' Connectors that share a trunk have the color of the shape they share.
#' @keywords internal
#' @noRd
connect_default_gradient <- function(s, from, to, color_given, style, dots, trunk = FALSE) {
  if (color_given || "gradient" %in% names(dots)) {
    return(s)
  }
  if (S7::S7_inherits(style, ob_style) && (length(style@color) > 0L || length(style@gradient) > 0L)) {
    return(s)
  }
  if (
    !S7::S7_inherits(s, has_style) ||
      !S7::prop_exists(s, "gradient") ||
      !S7::S7_inherits(from, has_style) ||
      !S7::S7_inherits(to, has_style)
  ) {
    return(s)
  }
  n <- s@length
  from_color <- connect_end_color(from, n)
  to_color <- connect_end_color(to, n)
  if (has_trunk(trunk)) {
    # a gradient would start again at each branch
    a <- trunk_anchors(from, n)
    b <- trunk_anchors(to, n)
    if (!is.null(a) && !is.null(b)) {
      s@color <- if (trunk_shared(a, b) %in% "to") to_color else from_color
      s@gradient <- list()
    }
    return(s)
  }
  same <- from_color == to_color
  s@color <- from_color
  # one that connect() set for the points it drew between is replaced
  s@gradient <- if (all(same)) {
    list()
  } else {
    purrr::map(seq_len(n), \(i) {
      if (same[i]) character(0) else c(from_color[i], to_color[i])
    })
  }
  s
}

#' The color a label was given, before it takes the style of its line
#' @param label the `label` argument of a line
#' @returns a character vector, empty if the label has no color of its own
#' @keywords internal
#' @noRd
label_own_color <- function(label) {
  if (S7::S7_inherits(label, ob_label)) {
    as.character(label@color)
  } else {
    character(0)
  }
}

#' Give the labels of lines the colors of their lines
#'
#' On a line with a gradient, a label takes the gradient's color at its
#' position, as marks do (see [mark_ticks()]). If that is hard to read on the
#' label's box, the label is darker or lighter than its line (DRAW-18 in
#' `dev/PRINCIPLES.md`; see `readable_color()`). A label that has a color of
#' its own keeps it; `NA` among other colors is not a color of its own.
#' @param label the lines' label, an [`ob_label`] (anything else is returned
#'   as it is)
#' @param own the color the label was given (label_own_color())
#' @param color,gradient the colors and gradients of the lines
#' @param n the number of lines
#' @keywords internal
#' @noRd
label_line_color <- function(label, own, color, gradient, n) {
  if (!S7::S7_inherits(label, ob_label) || (length(own) > 0 && all(is.na(own)))) {
    return(label)
  }
  k <- label@length
  if (k == 0 || n == 0 || (length(own) > 0 && !anyNA(own))) {
    return(label)
  }
  i <- rep_len(seq_len(n), k)
  line_color <- if (length(color) == 0) {
    rep(NA_character_, k)
  } else {
    rep_len(as.character(color), n)[i]
  }
  if (any(lengths(gradient) > 1)) {
    gradient <- rep_len(gradient, n)[i]
    position <- label@position
    position[is.na(position)] <- 0.5
    position <- rep_len(if (length(position) == 0) 0.5 else position, k)
    space <- diagram_option("gradient_space")
    for (l in which(lengths(gradient) > 1)) {
      g <- gradient[[l]]
      line_color[l] <- gradient_colours_at(
        g,
        seq(0, 1, length.out = length(g)),
        position[l],
        space
      )
    }
  }
  # a label is on its own box, which is the color of the page if it is not set. What is behind
  # a label with no box is not known until the plot is built (see
  # page_label_layers())
  box <- if (length(label@fill) == 0) paper_color() else as.character(label@fill)
  line_color <- readable_color(line_color, rep_len(box, k))
  if (length(own) > 0) {
    own <- rep_len(own, k)
    line_color <- ifelse(is.na(own), line_color, own)
  }
  if (all(is.na(line_color))) {
    return(label)
  }
  label@color <- one_if_same(line_color)
  label
}

#' Give the labels of a connector its color, once the default color or
#' gradient has been set (connect_default_gradient())
#' @param s a connector
#' @param label the label as it was given
#' @keywords internal
#' @noRd
connect_label_color <- function(s, label) {
  if (S7::S7_inherits(s, has_style) && S7::prop_exists(s, "gradient")) {
    s@label <- label_line_color(
      s@label,
      label_own_color(label),
      s@color,
      s@gradient,
      s@length
    )
  }
  s
}
