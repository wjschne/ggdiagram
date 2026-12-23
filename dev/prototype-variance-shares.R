# Prototype: how much of each variable's variance is explained, drawn in the
# nodes of a path diagram (2026-12-23).
#
#   d <- ob_path_diagram(fit)
#   shares <- path_shares(d, by = "origin")
#   draw_shares(d, shares)
#
# Run from the package folder, after devtools::load_all().

# Numbers ----

# The standardized model: paths `A` (row = outcome, column = predictor) and
# covariances `S` of the exogenous variables and residuals, so that the
# correlations are (I - A)^-1 S (I - A)^-T
standardized_model <- function(d) {
  pt <- d@data
  if (!("std.all" %in% names(pt))) {
    cli::cli_abort("The model has no standardized estimates.")
  }
  v <- d@variables$id
  A <- S <- matrix(0, length(v), length(v), dimnames = list(v, v))
  l <- pt[pt$op == "=~", ]
  A[cbind(l$rhs, l$lhs)] <- l$std.all
  r <- pt[pt$op == "~", ]
  A[cbind(r$lhs, r$rhs)] <- r$std.all
  own <- pt[pt$op == "~~" & pt$lhs == pt$rhs, ]
  S[cbind(own$lhs, own$rhs)] <- own$std.all
  # lavaan gives covariances of residuals as correlations of the residuals
  k <- pt[pt$op == "~~" & pt$lhs != pt$rhs, ]
  k$cov <- k$std.all * sqrt(S[cbind(k$lhs, k$lhs)] * S[cbind(k$rhs, k$rhs)])
  S[cbind(k$lhs, k$rhs)] <- S[cbind(k$rhs, k$lhs)] <- k$cov
  Ti <- solve(diag(length(v)) - A)
  dimnames(Ti) <- dimnames(A)
  list(A = A, S = S, total = Ti, R = Ti %*% S %*% t(Ti))
}

# A row for each part of each outcome's variance. `source` is a variable,
# "explained", "shared", or "residual"; the shares of an outcome sum to 1.
#
# `by`:
# - "r2": explained or not
# - "direct": each predictor's squared path, and what the predictors share
#   because they are correlated (which can be negative)
# - "importance": each predictor's average contribution to R-squared over all
#   the orders in which predictors can be entered (Lindeman, Merenda, and
#   Gold; the Shapley value), which leaves nothing shared
# - "origin": traced back to the exogenous variables and disturbances the
#   variance started from, however many paths it took
path_shares <- function(d, by = c("r2", "direct", "importance", "origin")) {
  by <- rlang::arg_match(by)
  m <- standardized_model(d)
  v <- rownames(m$A)
  outcomes <- v[rowSums(m$A != 0) > 0]
  one <- function(y) {
    x <- v[m$A[y, ] != 0]
    b <- m$A[y, x]
    residual <- m$S[y, y]
    parts <- switch(
      by,
      r2 = c(explained = 1 - residual),
      direct = c(stats::setNames(b^2, x), shared = 1 - residual - sum(b^2)),
      importance = shapley_r2(m$R, y, x),
      origin = {
        # the effect on y of each exogenous variable or disturbance
        e <- m$total[y, ]
        e <- e[names(e) != y & abs(e) > 1e-12 & diag(m$S) > 0]
        own <- e^2 * diag(m$S)[names(e)]
        # the same order in every node: the variables furthest back first
        own <- own[order(rowSums(m$total != 0)[names(own)], match(names(own), v))]
        c(own, shared = 1 - residual - sum(own))
      }
    )
    parts <- parts[names(parts) != "shared" | abs(parts) > 1e-6]
    data.frame(id = y, source = c(names(parts), "residual"), share = c(unname(parts), residual))
  }
  do.call(rbind, lapply(outcomes, one))
}

shapley_r2 <- function(R, y, x) {
  r2 <- function(s) {
    if (length(s) == 0) 0 else sum(solve(R[s, s, drop = FALSE], R[s, y]) * R[s, y])
  }
  p <- length(x)
  out <- vapply(x, \(j) {
    others <- setdiff(x, j)
    sets <- unlist(lapply(0:(p - 1), \(k) utils::combn(length(others), k, simplify = FALSE)), recursive = FALSE)
    sum(vapply(sets, \(i) {
      s <- others[i]
      w <- factorial(length(s)) * factorial(p - length(s) - 1) / factorial(p)
      w * (r2(c(s, j)) - r2(s))
    }, 0))
  }, 0)
  stats::setNames(out, x)
}

# Drawing ----

share_palette <- c("#8DB7CF", "#F2B880", "#A8CF9A", "#D3A9CF", "#E9D27A", "#E59A95")

# Each source has a color. A variable's explained parts have the colors of
# their sources, and the rest its own color, or white if nothing depends on
# it. Circles are pies, from the top; other nodes are bars, from the top.
draw_shares <- function(d, shares, colors = NULL) {
  d_all <- standardized_model(d)$A
  v <- rownames(d_all)
  sources <- v[colSums(d_all != 0) > 0]
  if ("explained" %in% shares$source) {
    colors <- c(explained = colors[1] %||% "gray75")
  } else if (is.null(colors)) {
    colors <- stats::setNames(rep_len(share_palette, length(sources)), sources)
    for (s in sources) {
      d <- restyle(d, paths_from(!!s), color = class_color(unname(colors[s]))@darken(0.25)@color)
    }
  }
  fill_of <- \(s) if (s %in% names(colors)) unname(colors[s]) else "white"
  nodes <- c(
    if (S7::S7_inherits(d@latent)) unbind(d@latent),
    if (S7::S7_inherits(d@observed)) unbind(d@observed)
  )
  out <- list()
  for (o in nodes) {
    id <- o@id
    s <- shares[shares$id == id, ]
    if (any(s$share < -1e-6)) {
      cli::cli_warn("The parts of {.val {id}} cannot be drawn: one is negative.")
      next
    }
    if (nrow(s) == 0) {
      s <- data.frame(id = id, source = "residual", share = 1)
    }
    ends <- cumsum(s$share) / sum(s$share)
    starts <- c(0, ends[-length(ends)])
    round <- S7::S7_inherits(o, ob_circle)
    for (i in which(s$share > 1e-6)) {
      fill <- if (s$source[i] == "residual") {
        fill_of(id)
      } else if (s$source[i] == "shared") {
        "gray85"
      } else {
        fill_of(s$source[i])
      }
      shared <- s$source[i] == "shared"
      piece <- if (round && s$share[i] > 1 - 1e-6) {
        ob_circle(o@center, radius = o@radius, fill = fill, color = NA)
      } else if (round) {
        ob_wedge(
          ob_point(o@center@x, o@center@y),
          radius = o@radius,
          start = turn(0.25 - ends[i]),
          end = turn(0.25 - starts[i]),
          fill = fill,
          color = NA,
          pattern = if (shared) "lines" else list()
        )
      } else {
        band_of(o, starts[i], ends[i], fill, shared)
      }
      out <- c(out, list(piece))
    }
    outline <- o
    outline@fill <- NA_character_
    if (length(outline@color) == 0 || is.na(outline@color)) {
      outline@color <- "black"
    }
    out <- c(out, list(outline))
  }
  list(d, out)
}

# The part of a node between two fractions of its height, from the top, cut
# from its outline
band_of <- function(o, from, to, fill, shared) {
  p <- o@point_at(degree(seq(0, 359)))
  top <- max(p@y)
  h <- top - min(p@y)
  high <- top - from * h
  low <- top - to * h
  x <- p@x
  y <- pmin(pmax(p@y, low), high)
  # the outline's corners at the cuts
  at <- \(cut) range(p@x[order(abs(p@y - cut))[1:4]])
  keep <- p@y >= low - 1e-9 & p@y <= high + 1e-9
  xy <- rbind(
    cbind(x[keep], y[keep]),
    cbind(at(low), low),
    cbind(at(high), high)
  )
  xy <- xy[grDevices::chull(xy), ]
  ob_polygon(
    ob_point(xy[, 1], xy[, 2]),
    fill = fill,
    color = NA,
    pattern = if (shared) "lines" else list()
  )
}
