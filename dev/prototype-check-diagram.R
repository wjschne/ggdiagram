# Prototype: a list of the problems in a drawn diagram, as text
#
# Someone (or an AI) who writes a diagram in code without looking at it cannot
# tell that two boxes overlap or that a label covers an arrow.
# check_diagram() lays the plot out for a figure of a given size, on a device
# that keeps nothing, and lists what it finds, in words and as a tibble.
#
# It reads the plot, not the objects: shapes are the outlines in the built
# data, arrows their points, and labels the boxes their own geom makes. So it
# works on any plot made with ggdiagram(), however it was put together. The
# cost is that names of objects are gone. A shape is named by the text in it,
# and an arrow by what its ends are at.
#
# Run from the package root: source("dev/prototype-check-diagram.R")

devtools::load_all(quiet = TRUE)

# Reading a plot ----

# everything in mm from the lower left corner of the panel
read_diagram <- function(p, width, height) {
  # ragg finds the fonts of the system, which pdf(NULL) does not
  f <- tempfile(fileext = ".png")
  ragg::agg_png(f, width, height, units = "in", res = 72)
  on.exit({
    grDevices::dev.off()
    unlink(f)
  })
  built <- ggplot2::ggplot_build(p)
  gt <- ggplot2::ggplot_gtable(built)
  pp <- built@layout$panel_params[[1]]
  coord <- built@layout$coord
  # the room the title, legend, and margins leave for the panel
  room <- function(u, convert) {
    fixed <- u[!grepl("null", as.character(u))]
    sum(convert(fixed, "mm", valueOnly = TRUE))
  }
  fig <- c(width, height) * 25.4
  free <- fig - c(room(gt$widths, grid::convertWidth), room(gt$heights, grid::convertHeight))
  span <- c(diff(pp$x.range), diff(pp$y.range))
  mm <- min(free / span)
  to_mm <- \(x, y) cbind((x - pp$x.range[1]) * mm, (y - pp$y.range[1]) * mm)
  size <- span * mm

  shapes <- arrows <- labels <- list()
  for (k in seq_along(built@data)) {
    d <- built@data[[k]]
    layer <- built@plot@layers[[k]]
    if (nrow(d) == 0 || !all(c("x", "y") %in% names(d))) next
    kind <- class(layer$geom)
    if (all(c("xend", "yend") %in% names(d))) {
      for (i in seq_len(nrow(d))) {
        arrows[[length(arrows) + 1]] <- to_mm(c(d$x[i], d$xend[i]), c(d$y[i], d$yend[i]))
      }
    } else if (any(grepl("^GeomArrow", kind))) {
      for (g in split(d, d$group)) arrows[[length(arrows) + 1]] <- to_mm(g$x, g$y)
    } else if (any(grepl("^Geom(Label|Text)path$", kind))) {
      for (g in split(d, d$group)) labels <- c(labels, read_curve_label(g, to_mm))
    } else if ("GeomRichText" %in% kind) {
      labels <- c(labels, read_labels(d, layer, pp, coord, to_mm, size))
    } else if (any(c("GeomCircle", "GeomPolygon", "GeomShape") %in% kind)) {
      for (g in split(d, d$group)) {
        shapes[[length(shapes) + 1]] <- list(
          xy = to_mm(g$x, g$y),
          center = c(mean(range(g$x)), mean(range(g$y)))
        )
      }
    }
  }
  list(shapes = shapes, arrows = arrows, labels = labels, size = size, mm = mm,
    origin = c(pp$x.range[1], pp$y.range[1]))
}

# the box of each label's text, without its padding, and whether its geom
# noted that wrapped text does not fit
read_labels <- function(d, layer, pp, coord, to_mm, size) {
  params <- layer$geom_params[setdiff(names(layer$geom_params), "na.rm")]
  grid::pushViewport(grid::viewport(
    width = grid::unit(size[1], "mm"),
    height = grid::unit(size[2], "mm")
  ))
  on.exit(grid::popViewport())
  lapply(which(!is.na(d$label) & nzchar(d$label)), \(i) {
    r <- d[i, , drop = FALSE]
    angle <- r$angle %||% 0
    r$angle <- 0
    g <- do.call(layer$geom$draw_panel, c(list(r, pp, coord), params))
    label_overflow$text <- character(0)
    grid::grid.draw(g)
    noted <- length(label_overflow$text) > 0
    label_overflow$text <- character(0)
    side <- function(u, i, convert) {
      if (is.null(u)) 0 else convert(u[i], "mm", valueOnly = TRUE)
    }
    pad <- \(i, convert) {
      side(params$label.padding, i, convert) + side(params$label.margin, i, convert)
    }
    w <- grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE)
    h <- grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    hj <- just_number(r$hjust)
    vj <- just_number(r$vjust)
    u <- c(-hj * w + pad(4, grid::convertWidth), (1 - hj) * w - pad(2, grid::convertWidth))
    v <- c(-vj * h + pad(3, grid::convertHeight), (1 - vj) * h - pad(1, grid::convertHeight))
    a <- angle * pi / 180
    at <- to_mm(r$x, r$y)
    corner <- cbind(u[c(1, 2, 2, 1)], v[c(1, 1, 2, 2)])
    text <- gsub("<[^>]+>", "", gsub("<br ?/?>", " ", r$label))
    list(
      text = trimws(gsub("[*]+|\\s+", " ", text)),
      at = c(at),
      xy = cbind(
        at[1] + corner[, 1] * cos(a) - corner[, 2] * sin(a),
        at[2] + corner[, 1] * sin(a) + corner[, 2] * cos(a)
      ),
      center = c(r$x, r$y),
      wraps = !is.null(set_or_null(params$text_width)) || !is.null(set_or_null(params$box_width)),
      noted = noted
    )
  })
}

# text along a curve, as a straight box at its place on the curve
read_curve_label <- function(g, to_mm) {
  text <- trimws(gsub("<[^>]+>|[*]+", "", g$label[1]))
  if (is.na(text) || !nzchar(text)) return(list())
  w <- walk(to_mm(g$x, g$y))
  h <- just_number(g$hjust[1])
  i <- min(nrow(w) - 1, max(2, round(1 + h * (nrow(w) - 1))))
  v <- w[i + 1, ] - w[i - 1, ]
  v <- v / sqrt(sum(v^2))
  gp <- grid::gpar(fontsize = g$size[1] * ggplot2::.pt, fontfamily = g$family[1])
  tg <- grid::textGrob(text, gp = gp)
  a <- grid::convertWidth(grid::grobWidth(tg), "mm", valueOnly = TRUE) / 2
  b <- grid::convertHeight(grid::grobHeight(tg), "mm", valueOnly = TRUE) / 2
  at <- w[i, ]
  xy <- rbind(at - a * v, at + a * v, at + a * v, at - a * v) +
    b * outer(c(-1, -1, 1, 1), c(-v[2], v[1]))
  list(list(
    text = text, at = at, xy = unname(xy), center = at, wraps = FALSE, noted = FALSE
  ))
}

# Geometry ----

area <- \(xy) abs(sum(xy[, 1] * c(xy[-1, 2], xy[1, 2]) - c(xy[-1, 1], xy[1, 1]) * xy[, 2])) / 2
common <- function(a, b) {
  o <- polyclip::polyclip(
    list(x = a[, 1], y = a[, 2]), list(x = b[, 1], y = b[, 2]), "intersection",
    fillA = "nonzero", fillB = "nonzero"
  )
  sum(vapply(o, \(q) area(cbind(q$x, q$y)), 1))
}
boxes_meet <- function(a, b) {
  all(apply(a, 2, min) < apply(b, 2, max)) && all(apply(b, 2, min) < apply(a, 2, max))
}
holds <- function(xy, pt) {
  polyclip::pointinpolygon(list(x = pt[1], y = pt[2]), list(x = xy[, 1], y = xy[, 2])) != 0
}
# points every `step` mm along a path
walk <- function(xy, step = 0.25) {
  len <- c(0, cumsum(sqrt(rowSums(diff(xy)^2))))
  at <- seq(0, max(len), length.out = max(2, ceiling(max(len) / step) + 1))
  cbind(stats::approx(len, xy[, 1], at, ties = "ordered")$y, stats::approx(len, xy[, 2], at, ties = "ordered")$y)
}
# distance from a point to an outline or a path
gap <- function(xy, pt, closed = TRUE) {
  a <- if (closed) rbind(xy, xy[1, ]) else xy
  p <- a[-nrow(a), , drop = FALSE]
  v <- a[-1, , drop = FALSE] - p
  t <- pmin(1, pmax(0, ((pt[1] - p[, 1]) * v[, 1] + (pt[2] - p[, 2]) * v[, 2]) / pmax(rowSums(v^2), 1e-12)))
  min(sqrt((p[, 1] + t * v[, 1] - pt[1])^2 + (p[, 2] + t * v[, 2] - pt[2])^2))
}
# the length (mm) of a path inside an outline
inside_mm <- function(path, xy) {
  if (!boxes_meet(path, xy)) return(0)
  w <- walk(path)
  step <- sqrt(sum((w[2, ] - w[1, ])^2))
  sum(polyclip::pointinpolygon(
    list(x = w[, 1], y = w[, 2]), list(x = xy[, 1], y = xy[, 2])
  ) == 1) * step
}

# Checking ----

check_diagram <- function(p, width = 6, height = 4) {
  if (!inherits(p, "ggplot")) p <- ggdiagram() + p
  r <- suppressWarnings(read_diagram(p, width, height))
  S <- r$shapes
  A <- r$arrows
  L <- r$labels
  round_at <- \(xy) paste0("(", paste(signif(xy, 3), collapse = ", "), ")")

  # the smallest shape around each label, which gives a shape its name
  S_area <- vapply(S, \(s) area(s$xy), 1)
  L_in <- vapply(L, \(l) {
    k <- which(vapply(S, \(s) holds(s$xy, l$at), NA))
    if (length(k) == 0) NA_integer_ else k[which.min(S_area[k])]
  }, 1L)
  short <- \(x) if (nchar(x) > 30) paste0(substr(x, 1, 27), "...") else x
  S_name <- vapply(seq_along(S), \(k) {
    i <- which(L_in == k)
    if (length(i) > 0) {
      sprintf("shape \"%s\"", short(L[[i[1]]]$text))
    } else {
      paste("shape at", round_at(S[[k]]$center))
    }
  }, "")
  L_name <- vapply(L, \(l) sprintf("text \"%s\"", short(l$text)), "")
  end_name <- function(pt) {
    near <- vapply(S, \(s) if (holds(s$xy, pt)) 0 else gap(s$xy, pt), 1)
    k <- which(near < 1)
    if (length(k) > 0) return(sub("^shape ", "", S_name[k[which.min(S_area[k])]]))
    i <- which(vapply(L, \(l) holds(l$xy, pt), NA))
    if (length(i) > 0) sub("^text ", "", L_name[i[1]]) else ""
  }
  A_name <- vapply(A, \(a) {
    e <- c(end_name(a[1, ]), end_name(a[nrow(a), ]))
    if (all(nzchar(e))) return(sprintf("arrow from %s to %s", e[1], e[2]))
    paste("line at", round_at(colMeans(a) / r$mm + r$origin))
  }, "")

  found <- list()
  add <- function(problem, what, with, mm, message) {
    found[[length(found) + 1]] <<- tibble::tibble(
      problem = problem, what = what, with = with, mm = round(mm, 1), message = message
    )
  }
  pairs <- \(n) if (n < 2) list() else utils::combn(n, 2, simplify = FALSE)

  # shapes that overlap in part (one inside another is a background)
  for (ij in pairs(length(S))) {
    a <- S[[ij[1]]]$xy
    b <- S[[ij[2]]]$xy
    if (!boxes_meet(a, b)) next
    share <- common(a, b) / min(S_area[ij])
    if (share > 0.03 && share < 0.98) {
      add("shapes overlap", S_name[ij[1]], S_name[ij[2]], NA, sprintf(
        "%s and %s overlap (%d%% of the smaller).", S_name[ij[1]], S_name[ij[2]], round(100 * share)
      ))
    }
  }
  for (i in seq_along(L)) {
    l <- L[[i]]
    # text on the edge of a shape that it neither sits in nor names a point of
    for (j in setdiff(seq_along(S), L_in[i])) {
      s <- S[[j]]$xy
      if (holds(s, l$at) || gap(s, l$at) < 1 || !boxes_meet(l$xy, s)) next
      share <- common(l$xy, s) / area(l$xy)
      if (share > 0.1) {
        add("text on a shape", L_name[i], S_name[j], NA, sprintf(
          "%s is partly on %s.", L_name[i], S_name[j]
        ))
      }
    }
    # text outside its shape; text placed at the shape's edge names a point
    if (!is.na(L_in[i]) && gap(S[[L_in[i]]]$xy, l$at) > 1) {
      s <- S[[L_in[i]]]$xy
      out <- if (l$wraps) {
        l$noted
      } else {
        any(!apply(l$xy, 1, \(q) holds(s, q)) & apply(l$xy, 1, \(q) gap(s, q)) > 0.5)
      }
      if (out) {
        size <- apply(l$xy, 2, \(v) diff(range(v)))
        room <- apply(s, 2, \(v) diff(range(v)))
        add("text does not fit", L_name[i], S_name[L_in[i]], NA, sprintf(
          "%s does not fit in its shape%s.", L_name[i],
          if (l$wraps) "" else sprintf(
            " (text %.0f x %.0f mm, shape %.0f x %.0f mm)", size[1], size[2], room[1], room[2]
          )
        ))
      }
    }
    # text on arrows, apart from the one it labels or that ends at it
    near <- vapply(A, \(a) gap(a, l$at, closed = FALSE), 1)
    own <- if (length(near) > 0 && min(near) < 1) which.min(near) else 0
    for (k in setdiff(seq_along(A), own)) {
      a <- A[[k]]
      if (holds(l$xy, a[1, ]) || holds(l$xy, a[nrow(a), ])) next
      over <- inside_mm(a, l$xy)
      if (over > 0.5) {
        add("text on an arrow", L_name[i], A_name[k], over, sprintf(
          "%s is on the %s.", L_name[i], A_name[k]
        ))
      }
    }
    # text that runs off the figure
    off <- max(-l$xy, l$xy[, 1] - r$size[1], l$xy[, 2] - r$size[2])
    if (off > 2) {
      add("text off the figure", L_name[i], "", off, sprintf(
        "%s runs %.0f mm past the edge of the plot.", L_name[i], off
      ))
    }
  }
  # text on text
  for (ij in pairs(length(L))) {
    a <- L[[ij[1]]]$xy
    b <- L[[ij[2]]]$xy
    if (boxes_meet(a, b) && common(a, b) / min(area(a), area(b)) > 0.03) {
      add("text on text", L_name[ij[1]], L_name[ij[2]], NA, sprintf(
        "%s and %s overlap.", L_name[ij[1]], L_name[ij[2]]
      ))
    }
  }
  # arrows through shapes that they neither start nor end at
  for (k in seq_along(A)) {
    a <- A[[k]]
    for (j in seq_along(S)) {
      s <- S[[j]]$xy
      at_end <- \(q) holds(s, q) || gap(s, q) < 1
      if (at_end(a[1, ]) || at_end(a[nrow(a), ])) next
      through <- inside_mm(a, s)
      if (through > 1) {
        add("arrow through a shape", A_name[k], S_name[j], through, sprintf(
          "%s runs through %s.", A_name[k], S_name[j]
        ))
      }
    }
  }
  out <- if (length(found) > 0) do.call(rbind, found) else {
    tibble::tibble(problem = character(), what = character(), with = character(), mm = numeric(), message = character())
  }
  structure(out, class = c("diagram_check", class(out)), figure = c(width, height))
}

print.diagram_check <- function(x, ...) {
  f <- attr(x, "figure")
  cat(sprintf("%s in a figure of %g x %g inches\n",
    if (nrow(x) == 0) "No problems found" else paste(nrow(x), if (nrow(x) == 1) "problem" else "problems"),
    f[1], f[2]
  ))
  m <- paste0(toupper(substr(x$message, 1, 1)), substring(x$message, 2))
  if (nrow(x) > 0) cat(paste0("* ", m, "\n"), sep = "")
  invisible(x)
}
registerS3method("print", "diagram_check", print.diagram_check)

# Tries ----

box <- redefault(ob_rectangle, width = 2, height = 1)
broken <- list(
  "boxes too close" = {
    a <- box(label = "Input"); b <- box(x = 1.6, y = 0.4, label = "Output")
    ggdiagram() + a + b
  },
  "text too long" = ggdiagram() + box(label = "A label that is far too long") + box(x = 5, label = "ok"),
  "wrapped text too tall" = ggdiagram() +
    box(label = ob_label("Send the revised form to the committee for a review of every part", text_width = Inf)) +
    box(x = 6),
  "arrow through a box" = {
    a <- box(label = "A"); b <- box(x = 3, label = "B"); d <- box(x = 6, label = "C")
    ggdiagram() + a + b + d + connect(a, d)
  },
  "labels on a crossing" = {
    p <- ob_circle(x = c(0, 0, 6, 6), y = c(3, 0, 3, 0), radius = 0.6, label = c("a", "b", "c", "d"))
    ggdiagram() + p + connect(p[1], p[4], label = "one") + connect(p[2], p[3], label = "two")
  },
  "labels side by side" = ggdiagram() +
    ob_label(c("The first label", "The second label"), center = ob_point(c(0, 1), 0)) + ob_point(c(-3, 4), 0)
)
fine <- list(
  "row of boxes" = {
    a <- box(label = "A"); b <- box(x = 4, label = "B")
    ggdiagram() + a + b + connect(a, b, label = "to")
  },
  "on a background" = ggdiagram() + ob_rectangle(x = 2, width = 8, height = 3, fill = "gray95") +
    box(label = "A") + box(x = 4, label = "B"),
  "connected labels" = {
    l <- ob_label(c("Start", "Done"), ob_point(c(0, 4), 0), fill = "lightblue")
    ggdiagram() + l + connect(l[1], l[2])
  },
  "graph" = ggdiagram() + ob_graph(data.frame(
    from = c("A", "A", "B", "C"), to = c("B", "C", "D", "D"), label = c(".1", ".2", ".3", ".4")
  )),
  "path diagram" = ggdiagram() + ob_path_diagram("visual =~ .7*x1 + .8*x2 + .6*x3")
)
for (set in c("broken", "fine")) {
  for (n in names(get(set))) {
    cat("\n--", set, ":", n, "\n")
    print(check_diagram(get(set)[[n]]))
  }
}
