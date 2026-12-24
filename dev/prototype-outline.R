# Prototype: outlines that follow a set of objects (2026-12-24).
#
#   ob_outline(a, b, c)                      # a convex hull, rounded, 0.25 away
#   ob_outline(a, b, c, type = "contour")    # closer: follows the gaps
#   ob_outline(a, b, c, avoid = d)           # bends around d
#
# ob_rectangle(), ob_circle(), and ob_ellipse() have boxes, circles, and
# ellipses around objects already (`fit`). The result is an ob_polygon, so it
# can be connected to, placed, and labeled. Run after devtools::load_all().

# Every shape as a closed outline and every line as an open one: a list of
# lists with `x`, `y`, and `closed`
outlines_of <- function(o) {
  if (is.list(o) && !S7::S7_inherits(o)) {
    return(unlist(lapply(unname(o), outlines_of), recursive = FALSE))
  }
  if (S7::S7_inherits(o, ob_path_diagram)) {
    return(outlines_of(Filter(Negate(is.null), list(o@observed, o@latent, o@errors))))
  }
  if (S7::S7_inherits(o, ob_shape_list)) {
    return(outlines_of(S7::S7_data(o)))
  }
  if (S7::S7_inherits(o, ob_group)) {
    return(outlines_of(o@members))
  }
  if (o@length > 1) {
    return(outlines_of(unbind(o)))
  }
  as_out <- \(p, closed = TRUE) list(list(x = p$x, y = p$y, closed = closed))
  pt <- \(p) list(x = p@x, y = p@y)
  ring <- \(o) if (is.list(o@p)) o@p[[1]] else o@p
  if (S7::S7_inherits(o, ob_point)) return(as_out(pt(o), FALSE))
  if (S7::S7_inherits(o, ob_label)) return(as_out(pt(o@center), FALSE))
  if (S7::S7_inherits(o, ob_polygon)) return(as_out(pt(ring(o))))
  if (S7::S7_inherits(o, ob_segment)) return(as_out(pt(bind(c(o@p1, o@p2))), FALSE))
  if (S7::S7_inherits(o, ob_rectangle)) {
    return(as_out(pt(bind(c(o@northeast, o@northwest, o@southwest, o@southeast)))))
  }
  if (S7::S7_inherits(o, ob_arc) || S7::S7_inherits(o, ob_bezier) || S7::S7_inherits(o, ob_path)) {
    return(as_out(pt(o@midpoint(seq(0, 1, length.out = 60))), FALSE))
  }
  pg <- tryCatch(o@polygon, error = \(e) NULL)
  if (S7::S7_inherits(pg, ob_polygon)) return(as_out(pt(ring(pg))))
  if (is.data.frame(pg)) return(as_out(pg))
  as_out(pt(o@point_at(degree(seq(0, 358, 2)))))
}

# Each outline grown by `sep`, joined where they overlap
grow <- function(outs, sep, tol = sep / 200) {
  grown <- lapply(outs, \(o) {
    xy <- list(x = o$x, y = o$y)
    if (o$closed) {
      polyclip::polyoffset(xy, sep, jointype = "round", arctol = tol)
    } else {
      if (length(o$x) == 1) xy <- list(x = o$x + c(0, 1e-6), y = rep(o$y, 2))
      polyclip::polylineoffset(xy, sep, jointype = "round", endtype = "openround", arctol = tol)
    }
  })
  Reduce(\(a, b) polyclip::polyclip(a, b, "union", fillA = "nonzero", fillB = "nonzero"), grown)
}

area <- \(p) abs(sum(p$x * c(p$y[-1], p$y[1]) - c(p$x[-1], p$x[1]) * p$y)) / 2
offset_all <- \(ps, d, tol) polyclip::polyoffset(ps, d, jointype = "round", arctol = tol)
# outer rings only (closing can leave holes)
outer <- function(ps) {
  signed <- \(p) sum(p$x * c(p$y[-1], p$y[1]) - c(p$x[-1], p$x[1]) * p$y) / 2
  Filter(\(p) signed(p) > 1e-9, ps)
}

# Grown by `reach` and shrunk again, so that gaps narrower than twice `reach`
# are filled: the smallest reach that makes one piece, and a little more, so
# that no neck is thin
contour <- function(ps, sep, smooth) {
  tol <- sep / 200
  closed <- \(r) outer(offset_all(offset_all(ps, r, tol), -r, tol))
  size <- max(diff(range(unlist(lapply(ps, `[[`, "x")))), diff(range(unlist(lapply(ps, `[[`, "y")))))
  low <- 0
  high <- size
  for (k in 1:20) {
    mid <- (low + high) / 2
    if (length(closed(mid)) == 1) high <- mid else low <- mid
  }
  closed(max(high * smooth, sep))[[1]]
}

# What to cut from outline `p` to leave out `gone`. An object that is inside
# gets a bay to the edge: the shortest that does not cut into the members
bay <- function(p, gone, members) {
  cut <- polyclip::polyclip(list(p), gone, "minus")
  if (length(outer(cut)) == length(cut)) {
    return(gone)
  }
  size <- max(diff(range(p$x)), diff(range(p$y)))
  sweep <- function(g, th, len) {
    x <- c(g$x, g$x + len * cos(th))
    y <- c(g$y, g$y + len * sin(th))
    k <- rev(grDevices::chull(x, y))
    list(x = x[k], y = y[k])
  }
  for (g in gone) {
    one <- polyclip::polyclip(list(p), list(g), "minus")
    if (length(outer(one)) == length(one)) next
    best <- NULL
    for (th in seq(0, 2 * pi, length.out = 73)[-1]) {
      s <- sweep(g, th, 2 * size)
      hit <- polyclip::polyclip(members, list(s), "intersection")
      hit <- sum(vapply(hit, area, 1))
      taken <- sum(vapply(polyclip::polyclip(list(p), list(s), "intersection"), area, 1))
      if (is.null(best) || c(hit > 1e-6, taken)[1] < best$hit || (hit <= 1e-6 && taken < best$taken)) {
        best <- list(s = s, hit = hit > 1e-6, taken = taken)
      }
    }
    if (best$hit) {
      cli::cli_warn("An object to avoid is closed in by the members, so the outline goes around it.")
    } else {
      gone <- c(gone, list(best$s))
    }
  }
  gone
}

ob_outline <- function(
  ...,
  type = c("hull", "contour"),
  sep = 0.25,
  avoid = NULL,
  avoid_sep = sep,
  smooth = 1.5
) {
  type <- match.arg(type)
  dots <- rlang::list2(...)
  named <- rlang::have_name(dots)
  outs <- outlines_of(dots[!named])
  if (type == "hull") {
    xy <- cbind(unlist(lapply(outs, `[[`, "x")), unlist(lapply(outs, `[[`, "y")))
    k <- grDevices::chull(xy)
    p <- grow(list(list(x = xy[k, 1], y = xy[k, 2], closed = length(k) > 2)), sep)[[1]]
  } else {
    p <- contour(grow(outs, sep), sep, smooth)
  }
  if (!is.null(avoid)) {
    tol <- sep / 200
    left <- polyclip::polyclip(
      list(p),
      bay(p, grow(outlines_of(avoid), avoid_sep), grow(outs, sep / 2)),
      "minus",
      fillB = "nonzero"
    )
    # corners made by the cut are rounded: out (closing), then in (opening)
    r <- min(sep, avoid_sep) * 0.9
    left <- offset_all(offset_all(left, -r / 2, tol), r / 2, tol)
    left <- outer(left)
    if (length(left) > 1) {
      cli::cli_warn("The outline is cut in {length(left)} pieces by what it avoids; the largest is kept.")
      left <- left[which.max(vapply(left, area, 1))]
    }
    p <- left[[1]]
  }
  rlang::inject(ob_polygon(ob_point(p$x, p$y), !!!dots[named]))
}
